module fortweb_server
    !! A server that waits for all its connections at once in one thread. The
    !! program takes requests from `web_wait` in a loop and answers them. A
    !! connection without a request, and one that follows events, costs memory
    !! but no thread. A long calculation holds up all others.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, listener_t, network_close, network_finish, network_listen
    use fortstd_program, only: event_t, queue_t, queue_accept, queue_close, queue_folder, queue_open, &
        queue_read, queue_remove, queue_wait, queue_write, EVENT_CHANGED, EVENT_CLOSED, EVENT_CONNECTED, &
        EVENT_DATA, EVENT_NONE, EVENT_REMOVED, EVENT_RESCAN, EVENT_WRITTEN
    use fortstd_status, only: status_t
    use fortstd_string, only: to_lower
    use fortstd_system, only: folder_t, folder_close, folder_open, time_steady
    use fortweb_events, only: event_text
    use fortweb_message, only: answer_text, http_message_t, http_parser_t, status_phrase, &
        PARSER_HAS_MESSAGE, PARSER_REFUSES
    implicit none
    private

    public :: web_open, web_wait, web_answer, web_stream, web_tell, web_watch, web_close, web_guests

    integer, parameter, public :: WEB_NONE = 0, WEB_REQUEST = 1, WEB_CHANGED = 2

    integer(int64), parameter :: SECOND = 1000000000_int64
    integer(int64), parameter :: REST_OF_STREAM = 15*SECOND     ! then a comment, so that nobody between closes it
    integer(int64), parameter :: LEAVING = 2*SECOND             ! for the other side to read the last answer
    integer(int64), parameter :: LONGEST = 2_int64**62
    integer, parameter :: MOST_UNSENT = 16777216                ! bytes for a reader of events that does not read
    integer, parameter :: LISTENER_TAG = 0                      ! guests have 2*place and 2*place + 1, folders below 0

    type, public :: web_event_t
        integer :: kind = WEB_NONE
        integer :: guest = 0                    ! for the answer to a request
        type(http_message_t) :: request
        integer :: tag = 0                      ! of the folder with a change
        character(len=:), allocatable :: name   ! of what changed in it. Empty: anything
    end type web_event_t

    type :: guest_t
        integer :: number = 0                   ! 0 for a free place
        type(connection_t) :: connection
        type(http_parser_t) :: parser
        character(len=:), allocatable :: unsent
        integer(int64) :: deadline = LONGEST
        logical :: has_asked = .false.          ! the program has its request
        logical :: is_writing = .false., is_stream = .false., asks_head = .false.
        logical :: ends = .false.               ! after what is being written
        logical :: is_leaving = .false.         ! nothing more is sent
        logical :: has_finished = .false.       ! nothing more arrives
    end type guest_t

    type, public :: web_server_t
        integer :: port = 0
        integer(int64) :: most_body = 1048576               ! bytes of a request
        integer(int64) :: patience = 30*SECOND              ! nanoseconds, with a connection that rests
        integer :: most_guests = 1000                       ! at once, more are sent away
        type(listener_t), private :: listener
        type(queue_t), private :: queue
        type(guest_t), allocatable, private :: guests(:)
        integer, private :: last_number = 0
        integer(int64), private :: look_at = LONGEST        ! no deadline ends before
    end type web_server_t

contains

    subroutine web_open(server, status, port, address)
        !! Without a port the system chooses one, which is then in `server%port`.
        !! Only programs on this computer can connect, unless `address` is one
        !! of its addresses in the network, or empty for all of them. Set the
        !! limits in `server` afterwards.
        type(web_server_t), intent(out) :: server
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: port
        character(len=*), intent(in), optional :: address
        integer :: wanted

        wanted = 0
        if (present(port)) wanted = port
        allocate (server%guests(16))
        call queue_open(server%queue, status)
        if (.not. status%ok()) return
        call network_listen(server%listener, wanted, status, address)
        if (status%ok()) call queue_accept(server%queue, server%listener, LISTENER_TAG, status)
        server%port = server%listener%port
        if (.not. status%ok()) call web_close(server)
    end subroutine web_open

    subroutine web_close(server)
        type(web_server_t), intent(inout) :: server
        type(status_t) :: ignored
        integer :: place

        do place = 1, size(server%guests)
            if (server%guests(place)%number /= 0) call drop(server, place)
        end do
        call queue_close(server%queue, ignored)
        call network_close(server%listener, ignored)
    end subroutine web_close

    pure integer function web_guests(server)
        !! Number of open connections.
        type(web_server_t), intent(in) :: server

        web_guests = count(server%guests%number /= 0)
    end function web_guests

    subroutine web_watch(server, folder, tag, status)
        !! Changes in the folder, but not below it, come as WEB_CHANGED with
        !! this tag, which is not negative.
        type(web_server_t), intent(inout) :: server
        character(len=*), intent(in) :: folder
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(folder_t) :: opened
        type(status_t) :: ignored

        call folder_open(opened, folder, status)
        if (.not. status%ok()) return
        call queue_folder(server%queue, opened, -1 - tag, status, below=.false.)
        call folder_close(opened, ignored)
    end subroutine web_watch

    subroutine web_wait(server, event, status, limit)
        !! The next request or change, WEB_NONE after `limit` nanoseconds.
        !! Every request needs one `web_answer` or `web_stream`, at once or
        !! later.
        type(web_server_t), intent(inout) :: server
        type(web_event_t), intent(out) :: event
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        type(event_t) :: arrived
        integer(int64) :: finish, now

        now = time_steady()
        finish = LONGEST
        if (present(limit)) finish = now + min(max(0_int64, limit), LONGEST - now)
        do
            if (now >= server%look_at) call look_after(server, now)
            if (min(finish, server%look_at) == LONGEST) then
                call queue_wait(server%queue, arrived, status)
            else
                call queue_wait(server%queue, arrived, status, max(0_int64, min(finish, server%look_at) - now))
            end if
            if (.not. status%ok()) return
            now = time_steady()
            if (arrived%tag < 0 .and. arrived%kind /= EVENT_NONE) then
                call take_change(arrived, event)
            else if (arrived%kind /= EVENT_NONE) then
                call take_event(server, arrived, now, event)
            else if (now >= finish) then
                return
            end if
            if (event%kind /= WEB_NONE) return
        end do
    end subroutine web_wait

    subroutine web_answer(server, guest, answer)
        !! Does nothing if the guest has gone. Without a line for them, a
        !! browser is told not to keep the answer and not to guess its type.
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: guest
        type(http_message_t), intent(inout) :: answer
        character(len=:), allocatable :: text
        integer :: place

        place = place_of(server, guest)
        if (place == 0) return
        if (.not. server%guests(place)%has_asked) return
        if (.not. has_line(answer, 'cache-control')) call answer%set('Cache-Control', 'no-store')
        if (.not. has_line(answer, 'x-content-type-options')) call answer%set('X-Content-Type-Options', 'nosniff')
        server%guests(place)%ends = server%guests(place)%ends .or. answer%is_last
        answer%is_last = server%guests(place)%ends
        call answer_text(answer, text, without_body=server%guests(place)%asks_head)
        server%guests(place)%has_asked = .false.
        call send(server, place, text, time_steady())
    end subroutine web_answer

    subroutine web_stream(server, guest)
        !! Answers with a stream that lasts until the guest goes. `web_tell`
        !! sends events to it.
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: guest
        character(len=2), parameter :: NL = achar(13)//achar(10)
        integer :: place

        place = place_of(server, guest)
        if (place == 0) return
        if (.not. server%guests(place)%has_asked) return
        server%guests(place)%has_asked = .false.
        server%guests(place)%is_stream = .true.
        call send(server, place, 'HTTP/1.1 200 OK'//NL//'Content-Type: text/event-stream'//NL// &
            'Cache-Control: no-store'//NL//'X-Accel-Buffering: no'//NL//'Connection: close'//NL//NL// &
            'retry: 2000'//achar(10)//achar(10), time_steady())
    end subroutine web_stream

    subroutine web_tell(server, data, name, id, guest)
        !! An event to one stream, or without `guest` to all.
        type(web_server_t), intent(inout) :: server
        character(len=*), intent(in) :: data
        character(len=*), intent(in), optional :: name, id
        integer, intent(in), optional :: guest
        character(len=:), allocatable :: text
        integer(int64) :: now
        integer :: place

        call event_text(data, text, name, id)
        now = time_steady()
        do place = 1, size(server%guests)
            if (.not. server%guests(place)%is_stream) cycle
            if (present(guest)) then
                if (server%guests(place)%number /= guest) cycle
            end if
            call send(server, place, text, now)
        end do
    end subroutine web_tell

    ! connections

    pure integer function place_of(server, guest)
        type(web_server_t), intent(in) :: server
        integer, intent(in) :: guest

        place_of = 0
        if (guest > 0) place_of = findloc(server%guests%number, guest, dim=1)
    end function place_of

    subroutine take_change(arrived, event)
        type(event_t), intent(in) :: arrived
        type(web_event_t), intent(inout) :: event

        event%tag = -1 - arrived%tag
        event%name = ''
        select case (arrived%kind)
        case (EVENT_CHANGED, EVENT_REMOVED)
            if (allocated(arrived%text)) event%name = arrived%text
        case (EVENT_RESCAN, EVENT_CLOSED)
        case default
            return
        end select
        event%kind = WEB_CHANGED
    end subroutine take_change

    subroutine take_event(server, arrived, now, event)
        type(web_server_t), intent(inout) :: server
        type(event_t), intent(in) :: arrived
        integer(int64), intent(in) :: now
        type(web_event_t), intent(inout) :: event
        integer :: place

        if (arrived%kind == EVENT_CONNECTED) then
            if (arrived%status%ok()) call welcome(server, arrived%connection, now)
            return
        end if
        place = arrived%tag/2
        if (place < 1) return
        associate (guest => server%guests(place))
            select case (arrived%kind)
            case (EVENT_DATA)
                if (guest%is_leaving .or. guest%is_stream .or. guest%ends) return
                call guest%parser%add(arrived%text)
                if (guest%is_writing .or. guest%has_asked) then
                    ! further requests before the answer to this one
                    if (guest%parser%waiting() > server%most_body + guest%parser%most_head) call drop(server, place)
                    return
                end if
                call set_deadline(server, place, now + server%patience)
                call next_request(server, place, now, event)
            case (EVENT_WRITTEN)
                call go_on(server, place, now, event)
            case (EVENT_CLOSED)
                if (mod(arrived%tag, 2) == 0 .and. .not. (guest%is_stream .or. guest%is_leaving) .and. &
                    (guest%is_writing .or. guest%has_asked)) then
                    ! it sends no more, but may still read
                    guest%has_finished = .true.
                else
                    call drop(server, place)
                end if
            end select
        end associate
    end subroutine take_event

    subroutine welcome(server, connection, now)
        type(web_server_t), intent(inout) :: server
        type(connection_t), intent(in) :: connection
        integer(int64), intent(in) :: now
        type(guest_t), allocatable :: grown(:)
        type(connection_t) :: refused
        type(guest_t) :: nobody
        type(status_t) :: status
        integer :: place

        place = findloc(server%guests%number, 0, dim=1)
        if (web_guests(server) >= server%most_guests) then
            refused = connection
            call network_close(refused, status)
            return
        end if
        if (place == 0) then
            place = size(server%guests) + 1
            allocate (grown(2*size(server%guests)))
            grown(:size(server%guests)) = server%guests
            call move_alloc(grown, server%guests)
        end if
        server%last_number = modulo(server%last_number, huge(1)) + 1
        server%guests(place) = nobody
        server%guests(place)%number = server%last_number
        server%guests(place)%connection = connection
        server%guests(place)%parser%most_body = server%most_body
        call set_deadline(server, place, now + server%patience)
        call queue_read(server%queue, connection, 2*place, status)
        if (.not. status%ok()) call drop(server, place)
    end subroutine welcome

    subroutine drop(server, place)
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: place
        type(guest_t) :: nobody
        type(status_t) :: ignored

        call queue_remove(server%queue, 2*place)
        call queue_remove(server%queue, 2*place + 1)
        call network_close(server%guests(place)%connection, ignored)
        server%guests(place) = nobody
    end subroutine drop

    subroutine next_request(server, place, now, event)
        !! Gives the next one to the program, if it is complete.
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: place
        integer(int64), intent(in) :: now
        type(web_event_t), intent(inout) :: event
        type(http_message_t) :: refusal
        character(len=:), allocatable :: text
        integer :: state

        associate (guest => server%guests(place))
            call guest%parser%next(event%request, state)
            select case (state)
            case (PARSER_HAS_MESSAGE)
                event%kind = WEB_REQUEST
                event%guest = guest%number
                guest%has_asked = .true.
                guest%asks_head = event%request%method == 'HEAD'
                guest%ends = event%request%is_last
                guest%deadline = LONGEST
            case (PARSER_REFUSES)
                refusal%status = guest%parser%status
                refusal%is_last = .true.
                guest%ends = .true.
                call answer_text(refusal, text)
                call send(server, place, text, now)
            case default
                if (guest%has_finished) then
                    call drop(server, place)
                else if (guest%parser%wants_continue) then
                    guest%parser%wants_continue = .false.
                    call send(server, place, 'HTTP/1.1 100 '//trim(status_phrase(100))// &
                        repeat(achar(13)//achar(10), 2), now)
                end if
            end select
        end associate
    end subroutine next_request

    subroutine send(server, place, text, now)
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: place
        character(len=*), intent(in) :: text
        integer(int64), intent(in) :: now
        type(status_t) :: status

        associate (guest => server%guests(place))
            if (guest%is_writing) then
                if (.not. allocated(guest%unsent)) guest%unsent = ''
                guest%unsent = guest%unsent//text
                if (len(guest%unsent) > MOST_UNSENT) call drop(server, place)
                return
            end if
            guest%is_writing = .true.
            ! at least 64 KiB in a second
            call set_deadline(server, place, now + server%patience + len(text, int64)*(SECOND/65536))
            call queue_write(server%queue, guest%connection, text, 2*place + 1, status)
            if (.not. status%ok()) call drop(server, place)
        end associate
    end subroutine send

    subroutine go_on(server, place, now, event)
        !! After something was written.
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: place
        integer(int64), intent(in) :: now
        type(web_event_t), intent(inout) :: event
        character(len=:), allocatable :: text
        type(status_t) :: status

        associate (guest => server%guests(place))
            guest%is_writing = .false.
            if (allocated(guest%unsent)) then
                call move_alloc(guest%unsent, text)
                call send(server, place, text, now)
            else if (guest%is_stream) then
                call set_deadline(server, place, now + REST_OF_STREAM)
            else if (guest%ends .and. guest%has_finished) then
                call drop(server, place)
            else if (guest%ends) then
                ! closing at once could take the answer from a guest that still sends
                call network_finish(guest%connection, status)
                guest%is_leaving = .true.
                call set_deadline(server, place, now + LEAVING)
                if (.not. status%ok()) call drop(server, place)
            else
                call set_deadline(server, place, now + server%patience)
                call next_request(server, place, now, event)
            end if
        end associate
    end subroutine go_on

    subroutine set_deadline(server, place, deadline)
        type(web_server_t), intent(inout) :: server
        integer, intent(in) :: place
        integer(int64), intent(in) :: deadline

        server%guests(place)%deadline = deadline
        server%look_at = min(server%look_at, deadline)
    end subroutine set_deadline

    subroutine look_after(server, now)
        !! Drops guests that take too long and keeps streams open.
        type(web_server_t), intent(inout) :: server
        integer(int64), intent(in) :: now
        integer :: place

        do place = 1, size(server%guests)
            if (server%guests(place)%number == 0 .or. server%guests(place)%deadline > now) cycle
            if (server%guests(place)%is_stream .and. .not. server%guests(place)%is_writing) then
                call send(server, place, ': still here'//achar(10)//achar(10), now)
            else
                call drop(server, place)
            end if
        end do
        server%look_at = minval(server%guests%deadline)
    end subroutine look_after

    pure logical function has_line(message, name)
        type(http_message_t), intent(in) :: message
        character(len=*), intent(in) :: name
        integer :: i

        has_line = .true.
        do i = 1, message%names%n
            if (to_lower(message%names%items(i)%s) == name) return
        end do
        has_line = .false.
    end function has_line

end module fortweb_server
