module fortweb_hub
    !! A server for many connections on several cores. Some threads, the loops,
    !! only wait for connections and answer what is answered at once. Others,
    !! the workers, do what takes longer or waits for a disk.
    !!
    !!     call hub_open(hub, answer, status, port=8080)
    !!     ...
    !!     call hub_close(hub)
    !!
    !! `answer(exchange)` is a module procedure. It is called in a loop and
    !! either gives the answer, mostly by `exchange%reply`, or names a
    !! procedure that a worker calls: `exchange%later => search`.
    use, intrinsic :: iso_c_binding, only: c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: network_close, network_listen
    use fortstd_parallel, only: background_start, background_wait, bell_ring, lock_give, lock_take
    use fortstd_ready, only: network_allow, ready_add, ready_close, ready_open
    use fortstd_status, only: status_t
    use fortstd_system, only: random_name, system_cores, time_steady
    use fortweb_cover, only: new_cover
    use fortweb_events, only: event_text
    use fortweb_exchange, only: exchange_t, exchange_work, form_value, web_flow_t
    use fortweb_hub_loop, only: run_loop, run_worker
    use fortweb_hub_state
    implicit none
    private

    public :: hub_open, hub_close, hub_tell, hub_numbers, web_delay
    public :: exchange_t, exchange_work, form_value, web_flow_t, web_limits_t, web_numbers_t

    type, public :: web_hub_t
        integer :: port = 0
        type(hub_state_t), pointer, private :: state => null()
    end type web_hub_t

contains

    subroutine hub_open(hub, answer, status, port, address, context, limits, loops, workers, early, cover, &
            cover_context)
        !! Without a port the system chooses one, which is then in `hub%port`.
        !! Only programs on this computer can connect, unless `address` is one
        !! of its addresses in the network, or empty for all of them.
        !!
        !! `context` is in every exchange. `early` is called before the body of
        !! a request is read. It can allow a longer one with
        !! `exchange%most_body`, take it in pieces with `exchange%flow` or
        !! refuse it by a status from 400 on.
        type(web_hub_t), intent(out) :: hub
        procedure(exchange_work) :: answer
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: port, loops, workers
        character(len=*), intent(in), optional :: address
        type(c_ptr), intent(in), optional :: context, cover_context
        type(web_limits_t), intent(in), optional :: limits
        procedure(exchange_work), optional :: early
        procedure(new_cover), optional :: cover
        type(status_t) :: ignored
        integer :: wanted, n_loops, n_workers

        allocate (hub%state)
        hub%state%answer => answer
        if (present(early)) hub%state%early => early
        if (present(cover)) hub%state%cover => cover
        if (present(context)) hub%state%context = context
        if (present(cover_context)) hub%state%cover_context = cover_context
        if (present(limits)) hub%state%limits = limits
        n_loops = min(8, max(1, system_cores()/2))
        if (present(loops)) n_loops = max(1, loops)
        n_workers = max(4, system_cores())
        if (present(workers)) n_workers = max(0, workers)
        wanted = 0
        if (present(port)) wanted = port
        allocate (hub%state%loops(n_loops), hub%state%crew%threads(n_workers))
        call network_allow(hub%state%limits%guests + 1000_int64, ignored)
        call make_secret(hub%state, status)
        if (status%ok()) call network_listen(hub%state%listener, wanted, status, address)
        hub%port = hub%state%listener%port
        if (status%ok()) call start_threads(hub%state, status)
        if (.not. status%ok()) call hub_close(hub, 0_int64)
    end subroutine hub_open

    subroutine make_secret(state, status)
        type(hub_state_t), intent(inout) :: state
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: name

        call random_name(name, status)
        state%address_secret = name
    end subroutine make_secret

    subroutine start_threads(state, status)
        type(hub_state_t), intent(inout), target :: state
        type(status_t), intent(out) :: status
        integer :: k

        do k = 1, size(state%loops)
            associate (loop => state%loops(k))
                loop%hub => state
                loop%number = k
                allocate (loop%guests(64), loop%free(64))
                allocate (character(len=BUFFER_ROOM) :: loop%buffer, loop%out)
                call ready_open(loop%inbox%ready, status)
                if (status%ok() .and. k == 1) &
                    call ready_add(loop%inbox%ready, state%listener, 0_int64, status)
            end associate
            if (.not. status%ok()) return
        end do
        do k = 1, size(state%crew%threads)
            call background_start(state%crew%threads(k), run_worker, c_loc(state), status)
            if (.not. status%ok()) return
        end do
        do k = 1, size(state%loops)
            call background_start(state%loops(k)%thread, run_loop, c_loc(state%loops(k)), status)
            if (.not. status%ok()) return
        end do
    end subroutine start_threads

    subroutine hub_close(hub, limit)
        !! Nobody new comes in, and whoever has asked gets the answer, within
        !! `limit` nanoseconds, by default 10 seconds. After that it waits only
        !! for what workers do at that moment.
        type(web_hub_t), intent(inout) :: hub
        integer(int64), intent(in), optional :: limit
        type(status_t) :: ignored
        integer :: k

        if (.not. associated(hub%state)) return
        hub%state%stop_at = time_steady() + 10*SECOND
        if (present(limit)) hub%state%stop_at = time_steady() + min(max(0_int64, limit), LONGEST/2)
        do k = 1, size(hub%state%loops)
            if (hub%state%loops(k)%number > 0) call inbox_close(hub%state%loops(k)%inbox)
        end do
        do k = 1, size(hub%state%loops)
            call background_wait(hub%state%loops(k)%thread)
        end do
        call lock_take(hub%state%crew%lock)
        hub%state%crew%is_closed = .true.
        call bell_ring(hub%state%crew%bell, for_all=.true.)
        call lock_give(hub%state%crew%lock)
        do k = 1, size(hub%state%crew%threads)
            call background_wait(hub%state%crew%threads(k))
        end do
        do k = 1, size(hub%state%loops)
            call empty_inbox(hub%state%loops(k)%inbox)
            call ready_close(hub%state%loops(k)%inbox%ready)
        end do
        call network_close(hub%state%listener, ignored)
        deallocate (hub%state)
        hub%port = 0
    end subroutine hub_close

    subroutine empty_inbox(inbox)
        type(inbox_t), intent(inout) :: inbox
        type(exchange_t), pointer :: exchange
        type(note_t), pointer :: note
        type(status_t) :: ignored
        integer :: k

        do k = 1, inbox%n
            call network_close(inbox%arrived(k), ignored)
        end do
        do while (associated(inbox%returned))
            exchange => inbox%returned
            inbox%returned => exchange%next
            call exchange_free(exchange)
        end do
        do while (associated(inbox%first_note))
            note => inbox%first_note
            inbox%first_note => note%next
            deallocate (note)
        end do
    end subroutine empty_inbox

    subroutine hub_tell(hub, channel, data, name, id)
        !! An event to all who follow the channel, which an answer begins with
        !! `exchange%channel = 'name'`. Every thread may call this. Who does
        !! not read as fast as it is told is dropped and connects again.
        type(web_hub_t), intent(in) :: hub
        character(len=*), intent(in) :: channel, data
        character(len=*), intent(in), optional :: name, id
        character(len=:), allocatable :: text
        integer :: k

        if (.not. associated(hub%state)) return
        call event_text(data, text, name, id)
        do k = 1, size(hub%state%loops)
            call inbox_add_note(hub%state%loops(k)%inbox, channel, text)
        end do
    end subroutine hub_tell

    subroutine hub_numbers(hub, numbers)
        !! Of all loops together, each as it was when it last had nothing to do.
        type(web_hub_t), intent(in) :: hub
        type(web_numbers_t), intent(out) :: numbers
        type(web_numbers_t) :: own
        integer :: k

        if (.not. associated(hub%state)) return
        do k = 1, size(hub%state%loops)
            call lock_take(hub%state%loops(k)%shown_lock)
            own = hub%state%loops(k)%shown
            call lock_give(hub%state%loops(k)%shown_lock)
            numbers%guests = numbers%guests + own%guests
            numbers%followers = numbers%followers + own%followers
            numbers%connections = numbers%connections + own%connections
            numbers%requests = numbers%requests + own%requests
            numbers%refused = numbers%refused + own%refused
            numbers%received = numbers%received + own%received
            numbers%sent = numbers%sent + own%sent
            numbers%delays = numbers%delays + own%delays
        end do
        call lock_take(hub%state%crew%lock)
        numbers%waiting = hub%state%crew%n_waiting
        call lock_give(hub%state%crew%lock)
    end subroutine hub_numbers

    pure integer(int64) function web_delay(numbers, share) result(time)
        !! Nanoseconds within which this share of the answers was sent, for
        !! example 0.99. From the end of the request until the system had the
        !! whole answer, up to 12.5 % too large.
        type(web_numbers_t), intent(in) :: numbers
        real, intent(in) :: share
        integer(int64) :: needed, n
        integer :: class

        time = 0
        n = 0
        needed = max(1_int64, ceiling(share*real(sum(numbers%delays), kind(1d0)), int64))
        if (sum(numbers%delays) == 0) return
        do class = 0, DELAYS - 1
            n = n + numbers%delays(class)
            if (n >= needed) exit
        end do
        class = min(class, DELAYS - 1)
        time = 128*shiftl(int(9 + modulo(class, 8), int64), class/8)
    end function web_delay

end module fortweb_hub
