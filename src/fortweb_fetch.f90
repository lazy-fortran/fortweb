module fortweb_fetch
    !! Many requests at once to many servers in one thread. Connections stay
    !! open for the next request to the same server.
    !!
    !!     call fetch_open(fetcher, status)
    !!     request%url = 'http://example.org/'
    !!     call fetch_start(fetcher, request)
    !!     call fetch_next(fetcher, answer, found, limit)
    !!     call fetch_close(fetcher)
    !!
    !! A fetcher belongs to one thread, except for `fetch_wake`.
    use, intrinsic :: iso_c_binding, only: c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_lookup, only: lookup_answer_t, lookup_close, lookup_next, lookup_open
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_ready, only: network_allow, ready_close, ready_event_t, ready_open, ready_wait, ready_wake
    use fortstd_status, only: status_fail, status_t, STD_ERR_BUSY, STD_ERR_UNSUPPORTED
    use fortstd_system, only: time_sleep, time_steady
    use fortweb_cover, only: new_cover
    use fortweb_fetch_line
    use fortweb_fetch_state
    use fortweb_head, only: CRLF
    use fortweb_url, only: url_host, url_parse, url_t
    implicit none
    private

    public :: fetch_open, fetch_start, fetch_next, fetch_running, fetch_wake, fetch_close
    public :: fetch_answer_t, fetch_limits_t, fetch_request_t, may_connect

    integer(int64), parameter :: LOOK = SECOND/10

    type, public :: web_fetcher_t
        type(fetch_state_t), pointer, private :: state => null()
    end type web_fetcher_t

contains

    subroutine fetch_open(fetcher, status, limits, allows, context, lookups, cover, cover_context)
        !! `allows(address, context)` can refuse addresses, which it sees after
        !! each search for a name. `lookups` threads search. Without a cover
        !! only http is possible.
        type(web_fetcher_t), intent(out) :: fetcher
        type(status_t), intent(out) :: status
        type(fetch_limits_t), intent(in), optional :: limits
        procedure(may_connect), optional :: allows
        type(c_ptr), intent(in), optional :: context, cover_context
        integer, intent(in), optional :: lookups
        procedure(new_cover), optional :: cover
        integer :: threads

        allocate (fetcher%state)
        associate (state => fetcher%state)
            if (present(limits)) state%limits = limits
            if (present(allows)) state%allows => allows
            if (present(cover)) state%cover => cover
            if (present(context)) state%context = context
            if (present(cover_context)) state%cover_context = cover_context
            threads = 16
            if (present(lookups)) threads = lookups
            allocate (state%lines(64), state%free(64), state%goals(64))
            state%goals = 0
            allocate (character(len=BUFFER_ROOM) :: state%buffer)
            call ready_open(state%ready, status)
            if (status%ok()) call lookup_open(state%lookup, status, threads, state%ready)
        end associate
        if (.not. status%ok()) call fetch_close(fetcher)
    end subroutine fetch_open

    subroutine fetch_start(fetcher, request)
        !! Returns at once. Also what cannot even begin comes as an answer.
        type(web_fetcher_t), intent(in) :: fetcher
        type(fetch_request_t), intent(in) :: request
        type(fetch_state_t), pointer :: state
        type(task_t), pointer :: task
        type(status_t) :: status, ignored
        integer :: place

        state => fetcher%state
        state%now = time_steady()
        state%n_running = state%n_running + 1
        if (modulo(state%n, 1000) == 999) call network_allow(state%n + 2000_int64, ignored)
        call make_task(state, request, task, status)
        place = 0
        if (status%ok()) place = line_of_goal(state, task)
        if (place == 0) call line_take(state, place)
        state%lines(place)%task => task
        if (status%ok()) then
            call line_begin(state, place)
        else
            call line_fail(state, place, status)
        end if
    end subroutine fetch_start

    subroutine make_task(state, request, task, status)
        type(fetch_state_t), intent(in) :: state
        type(fetch_request_t), intent(in) :: request
        type(task_t), pointer, intent(out) :: task
        type(status_t), intent(out) :: status
        type(url_t) :: url
        character(len=:), allocatable :: method, host

        allocate (task)
        task%answer%tag = request%tag
        task%started = state%now
        task%deadline = state%now + state%limits%whole
        if (allocated(request%flow)) task%answer%flow = request%flow
        task%most_body = state%limits%body_size
        if (request%most_body >= 0) task%most_body = request%most_body
        task%text = ''
        call url_parse(request%url, url, status)
        if (.not. status%ok()) return
        if (url%scheme /= 'http' .and. .not. (url%scheme == 'https' .and. associated(state%cover))) then
            status = status_fail(STD_ERR_UNSUPPORTED, url%scheme//' is not possible')
            return
        end if
        task%scheme = url%scheme
        task%host = url%host
        task%port = url%port
        if (allocated(request%address)) call task%addresses%push(request%address)
        method = 'GET'
        if (allocated(request%method)) method = request%method
        task%is_head = method == 'HEAD'
        task%may_repeat = any(method == ['GET    ', 'HEAD   ', 'PUT    ', 'DELETE ', 'OPTIONS'])
        call url_host(url%host, url%port, host, merge(443, 80, url%scheme == 'https'))
        task%text = method//' '//url%target//' HTTP/1.1'//CRLF//'Host: '//host//CRLF
        if (allocated(request%lines)) task%text = task%text//request%lines
        if (allocated(request%body)) then
            call add_body(task%text, request%body)
        else if (method == 'POST' .or. method == 'PUT') then
            call add_body(task%text, '')
        else
            task%text = task%text//CRLF
        end if
    end subroutine make_task

    pure subroutine add_body(text, body)
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), intent(in) :: body
        character(len=20) :: size

        write (size, '(i0)') len(body, int64)
        text = text//'Content-Length: '//trim(size)//CRLF//CRLF//body
    end subroutine add_body

    subroutine fetch_next(fetcher, answer, found, limit)
        !! The next answer, in the order in which they arrive. Waits at most
        !! `limit` nanoseconds for one, and only here the work goes on. Also
        !! returns after `fetch_wake`.
        type(web_fetcher_t), intent(in) :: fetcher
        type(fetch_answer_t), intent(out) :: answer
        logical, intent(out) :: found
        integer(int64), intent(in) :: limit
        integer(int64) :: until
        logical :: is_woken

        until = time_steady() + min(limit, LONGEST/2)
        do
            call take_done(fetcher%state, answer, found)
            if (found) return
            call go_on(fetcher%state, until, is_woken)
            if (associated(fetcher%state%first_done)) cycle
            if (is_woken .or. fetcher%state%now >= until) return
        end do
    end subroutine fetch_next

    subroutine take_done(state, answer, found)
        type(fetch_state_t), intent(inout) :: state
        type(fetch_answer_t), intent(inout) :: answer
        logical, intent(out) :: found
        type(task_t), pointer :: task

        task => state%first_done
        found = associated(task)
        if (.not. found) return
        state%first_done => task%next
        if (.not. associated(state%first_done)) state%last_done => null()
        associate (own => task%answer)
            answer%tag = own%tag
            answer%status = own%status
            answer%code = own%code
            answer%head = own%head
            answer%is_whole = own%is_whole
            answer%time_connected = own%time_connected
            answer%time_answered = own%time_answered
            answer%time_ended = own%time_ended
            call move_alloc(own%head_text, answer%head_text)
            call move_alloc(own%body, answer%body)
            call move_alloc(own%address, answer%address)
            call move_alloc(own%flow, answer%flow)
        end associate
        deallocate (task)
    end subroutine take_done

    subroutine go_on(state, until, is_woken)
        !! One wait and what follows from it.
        type(fetch_state_t), intent(inout) :: state
        integer(int64), intent(in) :: until
        logical, intent(out) :: is_woken
        type(ready_event_t) :: events(256)
        type(lookup_answer_t) :: found
        type(status_t) :: status
        integer(int64) :: asleep
        integer :: n, k, place
        logical :: is_there

        asleep = max(0_int64, min(until, state%look_at) - time_steady())
        call ready_wait(state%ready, events, n, status, asleep)
        if (.not. status%ok()) call time_sleep(SECOND/100)
        state%now = time_steady()
        call lock_take(state%lock)
        is_woken = state%is_woken
        state%is_woken = .false.
        call lock_give(state%lock)
        do k = 1, n
            place = int(modulo(events(k)%tag, int(PLACES, int64)))
            if (state%lines(place)%tag /= events(k)%tag) cycle
            if (events(k)%can_write .and. .not. events(k)%has_ended) call line_write(state, place)
            if (state%lines(place)%tag /= events(k)%tag) cycle
            if (events(k)%can_read .or. events(k)%has_ended) call line_read(state, place)
        end do
        do
            call lookup_next(state%lookup, found, is_there)
            if (.not. is_there) exit
            place = int(modulo(found%tag, int(PLACES, int64)))
            if (state%lines(place)%tag == found%tag) call line_found(state, place, found)
        end do
        if (state%now >= state%look_at) call look_after(state)
    end subroutine go_on

    subroutine look_after(state)
        !! Who is late.
        type(fetch_state_t), intent(inout) :: state
        integer :: k

        state%look_at = state%now + LOOK
        do k = 1, state%n
            if (state%lines(k)%step == FREE .or. state%lines(k)%deadline > state%now) cycle
            if (state%lines(k)%step == RESTS) then
                call line_drop(state, k)
            else
                call line_fail(state, k, status_fail(STD_ERR_BUSY, 'nothing came in time'))
            end if
        end do
    end subroutine look_after

    pure integer function fetch_running(fetcher)
        !! Requests without an answer so far.
        type(web_fetcher_t), intent(in) :: fetcher

        fetch_running = 0
        if (associated(fetcher%state)) fetch_running = fetcher%state%n_running
    end function fetch_running

    subroutine fetch_wake(fetcher)
        !! Every thread may call this, so that `fetch_next` returns.
        type(web_fetcher_t), intent(in) :: fetcher

        call lock_take(fetcher%state%lock)
        fetcher%state%is_woken = .true.
        call lock_give(fetcher%state%lock)
        call ready_wake(fetcher%state%ready)
    end subroutine fetch_wake

    subroutine fetch_close(fetcher)
        !! Requests without an answer are given up.
        type(web_fetcher_t), intent(inout) :: fetcher
        type(fetch_answer_t) :: answer
        logical :: found
        integer :: k

        if (.not. associated(fetcher%state)) return
        associate (state => fetcher%state)
            call lookup_close(state%lookup)
            do k = 1, state%n
                if (.not. associated(state%lines(k)%task)) cycle
                state%lines(k)%task%may_repeat = .false.
                state%lines(k)%task%n_tried = huge(1)
                call line_fail(state, k, status_fail(STD_ERR_BUSY, 'given up'))
            end do
            do k = 1, state%n
                if (state%lines(k)%step /= FREE) call line_drop(state, k)
            end do
            do
                call take_done(state, answer, found)
                if (.not. found) exit
            end do
            call ready_close(state%ready)
        end associate
        deallocate (fetcher%state)
    end subroutine fetch_close

end module fortweb_fetch
