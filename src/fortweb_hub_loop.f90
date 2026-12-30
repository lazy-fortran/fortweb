module fortweb_hub_loop
    !! The threads of a hub: loops that wait for connections, and workers that
    !! wait for exchanges.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, network_accept, network_close
    use fortstd_parallel, only: bell_wait, lock_give, lock_take
    use fortstd_ready, only: ready_add, ready_event_t, ready_remove, ready_wait
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_system, only: time_now, time_sleep, time_steady
    use fortweb_exchange, only: exchange_t
    use fortweb_hub_guest
    use fortweb_hub_request, only: do_turn
    use fortweb_hub_send
    use fortweb_hub_state
    implicit none
    private

    public :: run_loop, run_worker

    integer(int64), parameter :: LISTENER_TAG = 0
    integer, parameter :: MOST_NEW = 256            ! connections before the others have their turn

contains

    recursive subroutine run_loop(context)
        type(c_ptr), intent(in) :: context
        type(loop_t), pointer :: loop
        type(ready_event_t) :: events(256)
        type(status_t) :: status
        integer :: n, k

        call c_f_pointer(context, loop)
        loop%now = time_steady()
        call look_after(loop)
        do
            call show_numbers(loop)
            call ready_wait(loop%inbox%ready, events, n, status, max(0_int64, loop%look_at - loop%now))
            if (.not. status%ok()) call time_sleep(SECOND/100)
            loop%now = time_steady()
            call open_inbox(loop)
            do k = 1, n
                if (events(k)%tag == LISTENER_TAG) then
                    call welcome(loop)
                else
                    call take_event(loop, events(k))
                end if
            end do
            if (loop%now >= loop%look_at) call look_after(loop)
            if (.not. loop%is_stopping) cycle
            if (loop%numbers%guests == 0 .or. loop%now >= loop%hub%stop_at) exit
        end do
        do k = 1, loop%n
            if (loop%guests(k)%step /= FREE) call guest_drop(loop, k)
        end do
    end subroutine run_loop

    subroutine take_event(loop, event)
        type(loop_t), intent(inout) :: loop
        type(ready_event_t), intent(in) :: event
        integer :: place, outcome

        place = int(modulo(event%tag, int(PLACES, int64)))
        ! it may have been dropped after the wait
        if (loop%guests(place)%tag /= event%tag) return
        if (event%has_ended) then
            call guest_drop(loop, place)
            return
        end if
        if (event%can_write) then
            if (loop%guests(place)%step == WRITES) then
                call guest_go_on(loop, place)
            else
                call send_some(loop, loop%guests(place), outcome)
                if (outcome == SENT_FAILED) call guest_drop(loop, place)
            end if
        end if
        if (.not. event%can_read) return
        if (loop%guests(place)%tag == event%tag) call guest_receive(loop, place)
    end subroutine take_event

    subroutine welcome(loop)
        !! The first loop accepts for all, each in turn.
        type(loop_t), intent(inout) :: loop
        type(connection_t) :: connection
        type(status_t) :: status
        integer :: k, goal

        if (loop%is_stopping) return
        do k = 1, MOST_NEW
            call network_accept(connection, loop%hub%listener, status, 0_int64)
            if (status%code == STD_ERR_BUSY) return
            if (.not. status%ok()) then
                ! no more open files, for example, which would be told again and again
                call ready_remove(loop%inbox%ready, loop%hub%listener)
                loop%hub%is_deaf = .true.
                return
            end if
            if (.not. hub_enter(loop%hub)) then
                loop%numbers%refused = loop%numbers%refused + 1
                call network_close(connection, status)
                cycle
            end if
            goal = 1 + modulo(loop%hub%n_accepted, size(loop%hub%loops))
            loop%hub%n_accepted = modulo(loop%hub%n_accepted + 1, huge(1))
            if (goal == loop%number) then
                call guest_enter(loop, connection)
            else
                call inbox_add_connection(loop%hub%loops(goal)%inbox, connection)
            end if
        end do
    end subroutine welcome

    subroutine open_inbox(loop)
        type(loop_t), intent(inout) :: loop
        type(connection_t), allocatable :: arrived(:)
        type(exchange_t), pointer :: exchange, next
        type(note_t), pointer :: note, next_note
        logical :: is_closed
        integer :: k, n

        associate (inbox => loop%inbox)
            call lock_take(inbox%lock)
            inbox%is_woken = .false.
            n = inbox%n
            inbox%n = 0
            if (n > 0) call move_alloc(inbox%arrived, arrived)
            exchange => inbox%returned
            inbox%returned => null()
            note => inbox%first_note
            inbox%first_note => null()
            is_closed = inbox%is_closed
            call lock_give(inbox%lock)
        end associate
        do k = 1, n
            call guest_enter(loop, arrived(k))
        end do
        do while (associated(exchange))
            next => exchange%next
            call guest_return(loop, exchange)
            exchange => next
        end do
        do while (associated(note))
            next_note => note%next
            call tell_all(loop, note)
            deallocate (note)
            note => next_note
        end do
        if (is_closed .and. .not. loop%is_stopping) call begin_stop(loop)
    end subroutine open_inbox

    subroutine tell_all(loop, note)
        type(loop_t), intent(inout) :: loop
        type(note_t), intent(in) :: note
        integer :: k

        do k = 1, loop%n
            associate (guest => loop%guests(k))
                select case (guest%step)
                case (FOLLOWS)
                    if (guest%channel /= note%channel) cycle
                case (WAITS, WRITES)
                    if (.not. associated(guest%exchange)) cycle
                    if (guest%step == WAITS) cycle          ! its worker still writes the beginning
                    if (.not. allocated(guest%exchange%channel)) cycle
                    if (guest%exchange%channel /= note%channel) cycle
                case default
                    cycle
                end select
            end associate
            call guest_tell(loop, k, note%text)
        end do
    end subroutine tell_all

    subroutine begin_stop(loop)
        !! Who rests or follows goes at once, who waits for an answer gets it.
        type(loop_t), intent(inout) :: loop
        integer :: k

        loop%is_stopping = .true.
        if (loop%number == 1 .and. .not. loop%hub%is_deaf) call ready_remove(loop%inbox%ready, loop%hub%listener)
        do k = 1, loop%n
            select case (loop%guests(k)%step)
            case (RESTS, FOLLOWS, LEAVES)
                call guest_drop(loop, k)
            end select
        end do
    end subroutine begin_stop

    subroutine look_after(loop)
        !! Once in a second: who is late, and the date.
        type(loop_t), intent(inout) :: loop
        type(status_t) :: status
        integer :: k

        loop%look_at = loop%now + SECOND
        if (loop%is_stopping) loop%look_at = min(loop%look_at, loop%now + SECOND/20)
        call date_text(time_now()/SECOND, loop%date)
        if (loop%number == 1 .and. loop%hub%is_deaf .and. .not. loop%is_stopping) then
            loop%hub%is_deaf = .false.
            call ready_add(loop%inbox%ready, loop%hub%listener, LISTENER_TAG, status)
        end if
        do k = 1, loop%n
            if (loop%guests(k)%deadline > loop%now .or. loop%guests(k)%step == FREE) cycle
            if (loop%guests(k)%step == FOLLOWS .and. n_unsent(loop%guests(k)) == 0) then
                call guest_tell(loop, k, ':'//new_line('a')//new_line('a'))
            else
                call guest_drop(loop, k)
            end if
        end do
    end subroutine look_after

    pure subroutine date_text(seconds, text)
        !! As in "Sun, 06 Nov 1994 08:49:37 GMT".
        integer(int64), intent(in) :: seconds
        character(len=29), intent(out) :: text
        character(len=3), parameter :: DAYS(0:6) = ['Thu', 'Fri', 'Sat', 'Sun', 'Mon', 'Tue', 'Wed']
        character(len=3), parameter :: MONTHS(12) = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', &
            'Oct', 'Nov', 'Dec']
        integer :: days_since, rest, era, day_of_era, year_of_era, day_of_year, m, day, month, year

        days_since = int(seconds/86400)
        rest = int(modulo(seconds, 86400_int64))
        ! years begin in March, so that the day more is the last one
        era = (days_since + 719468)/146097
        day_of_era = days_since + 719468 - era*146097
        year_of_era = (day_of_era - day_of_era/1460 + day_of_era/36524 - day_of_era/146096)/365
        day_of_year = day_of_era - (365*year_of_era + year_of_era/4 - year_of_era/100)
        m = (5*day_of_year + 2)/153
        day = day_of_year - (153*m + 2)/5 + 1
        month = merge(m + 3, m - 9, m < 10)
        year = year_of_era + era*400 + merge(1, 0, month <= 2)
        write (text, '(a, ", ", i2.2, 1x, a, 1x, i4.4, 1x, i2.2, 2(":", i2.2), " GMT")') DAYS(modulo(days_since, 7)), &
            day, MONTHS(month), year, rest/3600, modulo(rest/60, 60), modulo(rest, 60)
    end subroutine date_text

    recursive subroutine run_worker(context)
        type(c_ptr), intent(in) :: context
        type(hub_state_t), pointer :: hub
        type(exchange_t), pointer :: exchange

        call c_f_pointer(context, hub)
        associate (crew => hub%crew)
            do
                call lock_take(crew%lock)
                do while (.not. associated(crew%first) .and. .not. crew%is_closed)
                    call bell_wait(crew%bell, crew%lock)
                end do
                exchange => crew%first
                if (associated(exchange)) then
                    crew%first => exchange%next
                    crew%n_waiting = crew%n_waiting - 1
                end if
                call lock_give(crew%lock)
                if (.not. associated(exchange)) exit
                call do_turn(exchange)
                call inbox_add_exchange(hub%loops(exchange%loop)%inbox, exchange)
            end do
        end associate
    end subroutine run_worker

end module fortweb_hub_loop
