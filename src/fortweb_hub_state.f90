module fortweb_hub_state
    !! What the threads of a hub share, and what each loop has for itself.
    !! A loop owns its connections. An exchange belongs to its loop, except
    !! between `crew_add` and its return through the inbox, when a worker has
    !! it alone.
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: fnv1a_string
    use fortstd_network, only: connection_t, listener_t
    use fortstd_parallel, only: background_t, bell_ring, bell_t, lock_give, lock_t, lock_take
    use fortstd_ready, only: ready_t, ready_wake
    use fortweb_body, only: body_t
    use fortweb_cover, only: new_cover, web_cover_t
    use fortweb_exchange, only: exchange_t, exchange_work
    implicit none
    private

    public :: inbox_add_connection, inbox_add_exchange, inbox_add_note, inbox_close, crew_add, hub_enter, &
        hub_leave, address_enter, exchange_free, count_delay, show_numbers

    integer(int64), parameter, public :: SECOND = 1000000000_int64, LONGEST = 2_int64**62

    ! what a connection does
    integer, parameter, public :: FREE = 0, RESTS = 1, READS_HEAD = 2, READS_BODY = 3, WAITS = 4, WRITES = 5, &
        LEAVES = 6, FOLLOWS = 7
    ! what a worker does with an exchange
    integer, parameter, public :: RUN_LATER = 1, TAKE_PIECE = 2, GIVE_PIECE = 3

    integer, parameter, public :: PLACES = 1048576          ! a tag is a place and PLACES times a number
    integer, parameter, public :: BUFFER_ROOM = 262144      ! bytes read or written at once
    integer, parameter, public :: DELAYS = 192              ! see `count_delay`
    integer, parameter :: ADDRESS_ROOM = 65536

    type, public :: web_limits_t
        !! Times in nanoseconds, sizes in bytes.
        integer :: guests = 20000                           ! connections at once, more are closed
        integer :: guests_of_address = 256                  ! from one address, not counted for this computer
        integer(int64) :: rest = 75*SECOND                  ! a connection between two requests
        integer(int64) :: head = 10*SECOND                  ! from the first byte to the end of the head
        integer(int64) :: progress = 20*SECOND              ! for the next 64 KiB of a body, both ways
        integer :: head_size = 32768
        integer(int64) :: body_size = 1048576               ! unless the exchange has its own limit
        integer :: waiting = 10000                          ! exchanges for the workers, then the answer is 503
        integer(int64) :: unread = 1048576                  ! events that a follower has not read
    end type web_limits_t

    type, public :: web_numbers_t
        !! Since the start, except for `guests`, `followers` and `waiting`.
        integer(int64) :: guests = 0, followers = 0, waiting = 0
        integer(int64) :: connections = 0, requests = 0, refused = 0, received = 0, sent = 0
        integer(int64) :: delays(0:DELAYS - 1) = 0          ! answers by their time, see `web_delay`
    end type web_numbers_t

    type, public :: guest_t
        integer(int64) :: tag = 0
        integer :: step = FREE
        type(connection_t) :: connection
        integer(int64) :: deadline = LONGEST, asked_at = 0
        character(len=:), allocatable :: address
        integer :: address_place = -1
        class(web_cover_t), allocatable :: cover
        ! what has arrived and is not used yet
        character(len=:), allocatable :: rest
        integer(int64) :: first = 1
        integer :: searched = 0
        integer(int64) :: progress = 0                      ! bytes since the deadline was set
        logical :: reads = .false., writes = .false.        ! as the system knows it
        logical :: has_finished = .false.                   ! it sends no more
        type(exchange_t), pointer :: exchange => null()
        type(body_t) :: body
        integer(int64) :: n_body = 0
        ! what is to be sent: `out`, then the content of the exchange, all of it sealed if there is a cover
        character(len=:), allocatable :: out, sealed
        integer(int64) :: n_out = 0, n_content = 0, n_sealed = 0
        logical :: is_chunked = .false.
        character(len=:), allocatable :: channel
    end type guest_t

    type, public :: note_t
        character(len=:), allocatable :: channel, text
        type(note_t), pointer :: next => null()
    end type note_t

    type, public :: inbox_t
        !! What other threads have for a loop.
        type(lock_t) :: lock
        type(ready_t) :: ready
        logical :: is_woken = .false., is_closed = .false.
        integer :: n = 0
        type(connection_t), allocatable :: arrived(:)
        type(exchange_t), pointer :: returned => null()
        type(note_t), pointer :: first_note => null(), last_note => null()
    end type inbox_t

    type, public :: loop_t
        type(hub_state_t), pointer :: hub => null()
        integer :: number = 0
        type(inbox_t) :: inbox
        type(guest_t), allocatable :: guests(:)
        integer, allocatable :: free(:)
        integer :: n = 0, n_free = 0
        integer(int64) :: last_number = 0
        character(len=:), allocatable :: buffer, out        ! BUFFER_ROOM each
        character(len=29) :: date = ''
        integer(int64) :: now = 0, look_at = 0
        logical :: is_stopping = .false.
        type(web_numbers_t) :: numbers
        type(lock_t) :: shown_lock
        type(web_numbers_t) :: shown                        ! a copy for the other threads
        type(background_t) :: thread
    end type loop_t

    type, public :: crew_t
        !! The workers and the exchanges that wait for one.
        type(lock_t) :: lock
        type(bell_t) :: bell
        type(exchange_t), pointer :: first => null(), last => null()
        integer :: n_waiting = 0
        logical :: is_closed = .false.
        type(background_t), allocatable :: threads(:)
    end type crew_t

    type, public :: hub_state_t
        type(listener_t) :: listener
        type(web_limits_t) :: limits
        type(loop_t), allocatable :: loops(:)
        type(crew_t) :: crew
        procedure(exchange_work), pointer, nopass :: answer => null(), early => null()
        procedure(new_cover), pointer, nopass :: cover => null()
        type(c_ptr) :: context = c_null_ptr, cover_context = c_null_ptr
        integer(int64) :: stop_at = LONGEST
        integer :: n_accepted = 0
        logical :: is_deaf = .false.                        ! the listener rests, since the system is full
        type(lock_t) :: door                                ! for the next two
        integer :: n_guests = 0
        integer :: of_address(0:ADDRESS_ROOM - 1) = 0
        character(len=16) :: address_secret = ''
    end type hub_state_t

contains

    subroutine inbox_add_connection(inbox, connection)
        type(inbox_t), intent(inout) :: inbox
        type(connection_t), intent(in) :: connection
        type(connection_t), allocatable :: grown(:)

        call lock_take(inbox%lock)
        if (.not. allocated(inbox%arrived)) allocate (inbox%arrived(64))
        if (inbox%n == size(inbox%arrived)) then
            allocate (grown(2*inbox%n))
            grown(:inbox%n) = inbox%arrived
            call move_alloc(grown, inbox%arrived)
        end if
        inbox%n = inbox%n + 1
        inbox%arrived(inbox%n) = connection
        call wake(inbox)
    end subroutine inbox_add_connection

    subroutine inbox_add_exchange(inbox, exchange)
        !! It belongs to the loop again.
        type(inbox_t), intent(inout) :: inbox
        type(exchange_t), pointer, intent(in) :: exchange

        call lock_take(inbox%lock)
        exchange%next => inbox%returned
        inbox%returned => exchange
        call wake(inbox)
    end subroutine inbox_add_exchange

    subroutine inbox_add_note(inbox, channel, text)
        type(inbox_t), intent(inout) :: inbox
        character(len=*), intent(in) :: channel, text
        type(note_t), pointer :: note

        allocate (note)
        note%channel = channel
        note%text = text
        call lock_take(inbox%lock)
        if (associated(inbox%first_note)) then
            inbox%last_note%next => note
        else
            inbox%first_note => note
        end if
        inbox%last_note => note
        call wake(inbox)
    end subroutine inbox_add_note

    subroutine inbox_close(inbox)
        !! The loop shall end.
        type(inbox_t), intent(inout) :: inbox

        call lock_take(inbox%lock)
        inbox%is_closed = .true.
        call wake(inbox)
    end subroutine inbox_close

    subroutine wake(inbox)
        !! Gives the lock back. One call of the system is enough for all that
        !! arrives until the loop looks.
        type(inbox_t), intent(inout) :: inbox
        logical :: was_woken

        was_woken = inbox%is_woken
        inbox%is_woken = .true.
        call lock_give(inbox%lock)
        if (.not. was_woken) call ready_wake(inbox%ready)
    end subroutine wake

    logical function crew_add(crew, exchange, turn, most) result(is_added)
        !! Not if `most` wait already or there is nobody to do it.
        type(crew_t), intent(inout) :: crew
        type(exchange_t), pointer, intent(in) :: exchange
        integer, intent(in) :: turn, most

        call lock_take(crew%lock)
        is_added = crew%n_waiting < most .and. .not. crew%is_closed .and. size(crew%threads) > 0
        if (is_added) then
            exchange%turn = turn
            exchange%next => null()
            if (associated(crew%first)) then
                crew%last%next => exchange
            else
                crew%first => exchange
            end if
            crew%last => exchange
            crew%n_waiting = crew%n_waiting + 1
            call bell_ring(crew%bell)
        end if
        call lock_give(crew%lock)
    end function crew_add

    subroutine exchange_free(exchange)
        type(exchange_t), pointer, intent(inout) :: exchange

        if (.not. associated(exchange)) return
        if (allocated(exchange%flow)) call exchange%flow%close()
        deallocate (exchange)
    end subroutine exchange_free

    logical function hub_enter(hub) result(has_room)
        type(hub_state_t), intent(inout) :: hub

        call lock_take(hub%door)
        has_room = hub%n_guests < hub%limits%guests
        if (has_room) hub%n_guests = hub%n_guests + 1
        call lock_give(hub%door)
    end function hub_enter

    subroutine hub_leave(hub, place)
        !! `place` is that of `address_enter`.
        type(hub_state_t), intent(inout) :: hub
        integer, intent(in) :: place

        call lock_take(hub%door)
        hub%n_guests = hub%n_guests - 1
        if (place >= 0) hub%of_address(place) = hub%of_address(place) - 1
        call lock_give(hub%door)
    end subroutine hub_leave

    subroutine address_enter(hub, address, place, is_welcome)
        !! Counts connections of one address in a table of fixed size, so that
        !! nobody can fill the memory with addresses. Owners of an IPv6 network
        !! have 2**64 of them, which count as one.
        type(hub_state_t), intent(inout) :: hub
        character(len=*), intent(in) :: address
        integer, intent(out) :: place
        logical, intent(out) :: is_welcome
        integer(int64) :: hash

        is_welcome = .true.
        place = -1
        if (len(address) == 0 .or. address == '::1' .or. index(address, '127.') == 1) return
        hash = fnv1a_string(hub%address_secret//address(:network_part(address)))
        place = int(iand(ieor(hash, shiftr(hash, 31)), int(ADDRESS_ROOM - 1, int64)))
        call lock_take(hub%door)
        is_welcome = hub%of_address(place) < hub%limits%guests_of_address
        if (is_welcome) hub%of_address(place) = hub%of_address(place) + 1
        call lock_give(hub%door)
        if (.not. is_welcome) place = -1
    end subroutine address_enter

    pure integer function network_part(address) result(n)
        !! The first four groups of an IPv6 address, all of an IPv4 one.
        character(len=*), intent(in) :: address
        integer :: groups

        groups = 0
        do n = 1, len(address)
            if (address(n:n) /= ':') cycle
            groups = groups + 1
            if (groups == 4) return
            if (n < len(address)) then
                if (address(n:n + 1) == '::') return
            end if
        end do
        n = len(address)
    end function network_part

    pure subroutine count_delay(numbers, time)
        !! Eight classes for each doubling, from 1 microsecond on. So a class
        !! is at most 12.5 % wide.
        type(web_numbers_t), intent(inout) :: numbers
        integer(int64), intent(in) :: time
        integer(int64) :: micro
        integer :: power, class

        micro = max(8_int64, time/128)      ! in units of 0.128 microseconds
        power = 63 - leadz(micro) - 3
        class = 8*power + int(shiftr(micro, power)) - 8
        class = min(DELAYS - 1, class)
        numbers%delays(class) = numbers%delays(class) + 1
    end subroutine count_delay

    subroutine show_numbers(loop)
        type(loop_t), intent(inout) :: loop

        call lock_take(loop%shown_lock)
        loop%shown = loop%numbers
        call lock_give(loop%shown_lock)
    end subroutine show_numbers

end module fortweb_hub_state
