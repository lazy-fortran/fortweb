module fortweb_hub_guest
    !! What happens on one connection of a loop: head, body, answer, and again.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, network_close, network_finish
    use fortstd_ready, only: network_partner_address, network_receive_now, ready_add, ready_remove
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    use fortweb_exchange, only: exchange_t
    use fortweb_hub_request
    use fortweb_hub_send
    use fortweb_hub_state
    implicit none
    private

    public :: guest_enter, guest_receive, guest_go_on, guest_drop, guest_return, guest_tell

    integer(int64), parameter :: LEAVING = 2*SECOND, KEEP_ALIVE = 15*SECOND
    integer, parameter :: FOR_HEADS = 16384             ! so that nobody holds a loop with many small requests

contains

    subroutine guest_enter(loop, connection)
        type(loop_t), intent(inout), target :: loop
        type(connection_t), intent(in) :: connection
        type(guest_t), pointer :: guest
        type(guest_t), allocatable :: grown(:)
        integer, allocatable :: more(:)
        type(status_t) :: status
        logical :: is_welcome
        integer :: place

        if (loop%n_free == 0) then
            if (loop%n == size(loop%guests)) then
                allocate (grown(2*loop%n), more(2*loop%n))
                grown(:loop%n) = loop%guests
                call move_alloc(grown, loop%guests)
                call move_alloc(more, loop%free)
            end if
            loop%n = loop%n + 1
            place = loop%n
        else
            place = loop%free(loop%n_free)
            loop%n_free = loop%n_free - 1
        end if
        guest => loop%guests(place)
        loop%last_number = loop%last_number + 1
        guest%tag = PLACES*loop%last_number + place
        guest%connection = connection
        guest%step = RESTS
        guest%deadline = loop%now + loop%hub%limits%rest
        loop%numbers%guests = loop%numbers%guests + 1
        loop%numbers%connections = loop%numbers%connections + 1
        call network_partner_address(connection, guest%address, status)
        call address_enter(loop%hub, guest%address, guest%address_place, is_welcome)
        if (associated(loop%hub%cover)) call loop%hub%cover(guest%cover, '', loop%hub%cover_context)
        guest%reads = .true.
        call ready_add(loop%inbox%ready, connection, guest%tag, status, reads=.true., writes=.false.)
        if (.not. is_welcome) loop%numbers%refused = loop%numbers%refused + 1
        if (.not. is_welcome .or. .not. status%ok()) call guest_drop(loop, place)
    end subroutine guest_enter

    subroutine guest_drop(loop, place)
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        type(guest_t) :: nobody
        type(status_t) :: ignored

        guest => loop%guests(place)
        ! a worker that has the exchange returns it, and then it is freed
        if (guest%step /= WAITS) call exchange_free(guest%exchange)
        call ready_remove(loop%inbox%ready, guest%connection)
        call network_close(guest%connection, ignored)
        call hub_leave(loop%hub, guest%address_place)
        if (guest%step == FOLLOWS) loop%numbers%followers = loop%numbers%followers - 1
        loop%numbers%guests = loop%numbers%guests - 1
        guest = nobody
        loop%n_free = loop%n_free + 1
        loop%free(loop%n_free) = place
    end subroutine guest_drop

    subroutine guest_receive(loop, place)
        !! After the system has said that there is something to read.
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        type(status_t) :: status
        integer(int64) :: got, room
        logical :: finished

        guest => loop%guests(place)
        if (guest%step == WAITS .or. guest%step == WRITES) then
            ! the next request comes after the answer to this one
            call set_interest(loop, guest, reads=.false., writes=guest%writes)
            return
        end if
        room = BUFFER_ROOM
        if (guest%step == RESTS .or. guest%step == READS_HEAD) room = FOR_HEADS
        call network_receive_now(guest%connection, loop%buffer(:room), got, finished, status)
        if (.not. status%ok()) then
            call guest_drop(loop, place)
            return
        end if
        loop%numbers%received = loop%numbers%received + got
        if (guest%step == LEAVES .or. guest%step == FOLLOWS) then
            if (finished) call guest_drop(loop, place)
            return
        end if
        guest%progress = guest%progress + got
        if (guest%progress >= WORTH_A_TURN .and. guest%step == READS_BODY) call mark_progress(loop, guest)
        if (allocated(guest%cover)) then
            call uncover(loop, guest, loop%buffer(:got), finished, status)
            if (.not. status%ok()) then
                call guest_drop(loop, place)
                return
            end if
        else if (got > 0) then
            call keep(guest, loop%buffer(:got))
        end if
        if (finished) then
            guest%has_finished = .true.
            call set_interest(loop, guest, reads=.false., writes=guest%writes)
        end if
        call guest_go_on(loop, place)
    end subroutine guest_receive

    subroutine keep(guest, text)
        type(guest_t), intent(inout) :: guest
        character(len=*), intent(in) :: text

        if (len(text) == 0) return
        if (allocated(guest%rest)) then
            guest%rest = guest%rest(guest%first:)//text
        else
            guest%rest = text
        end if
        guest%first = 1
    end subroutine keep

    subroutine uncover(loop, guest, arrived, finished, status)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        character(len=*), intent(in) :: arrived
        logical, intent(inout) :: finished
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: plain, reply
        integer :: outcome

        plain = ''
        reply = ''
        call guest%cover%open(arrived, plain, reply, status)
        if (guest%cover%has_finished) finished = .true.
        if (len(reply) > 0) then
            if (allocated(guest%sealed)) reply = guest%sealed(guest%n_sealed + 1:)//reply
            call move_alloc(reply, guest%sealed)
            guest%n_sealed = 0
            call send_some(loop, guest, outcome)
        end if
        if (status%ok()) call keep(guest, plain)
    end subroutine uncover

    subroutine guest_go_on(loop, place)
        !! As far as it goes without waiting.
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        logical :: has_moved

        guest => loop%guests(place)
        do
            has_moved = .true.
            select case (guest%step)
            case (RESTS)
                if (allocated(guest%rest)) then
                    guest%step = READS_HEAD
                    guest%deadline = loop%now + loop%hub%limits%head
                    guest%searched = 0
                else if (guest%has_finished .or. loop%is_stopping) then
                    call guest_drop(loop, place)
                    return
                else
                    has_moved = .false.
                end if
            case (READS_HEAD)
                call take_head(loop, guest, has_moved)
            case (READS_BODY)
                call take_body(loop, guest, has_moved)
            case (WRITES)
                call give_answer(loop, place)
                if (guest%step == WRITES) return
            case default
                return
            end select
            if (has_moved) cycle
            if (guest%has_finished) then
                call guest_drop(loop, place)        ! in the middle of a request
            else
                call set_interest(loop, guest, reads=.true., writes=guest%writes)
            end if
            return
        end do
    end subroutine guest_go_on

    subroutine guest_return(loop, exchange)
        !! A worker has done its turn.
        type(loop_t), intent(inout), target :: loop
        type(exchange_t), pointer, intent(inout) :: exchange
        integer :: place

        place = int(modulo(exchange%guest, int(PLACES, int64)))
        if (loop%guests(place)%tag /= exchange%guest) then
            call exchange_free(exchange)
            return
        end if
        call take_turn(loop, loop%guests(place))
        call guest_go_on(loop, place)
    end subroutine guest_return

    ! the answer

    subroutine give_answer(loop, place)
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        integer :: outcome

        guest => loop%guests(place)
        do
            outcome = SENT_FAILED
            if (associated(guest%exchange)) then
                if (guest%exchange%has_failed) exit
            end if
            call send_some(loop, guest, outcome)
            if (outcome /= NEEDS_PIECE) exit
            call hand_over(loop, guest, GIVE_PIECE)
            if (guest%step /= WRITES) return
        end do
        select case (outcome)
        case (SENT_FAILED)
            call guest_drop(loop, place)
        case (SENT_ALL)
            call end_answer(loop, place)
        end select
    end subroutine give_answer

    subroutine end_answer(loop, place)
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        logical :: stays

        guest => loop%guests(place)
        stays = .false.
        if (associated(guest%exchange)) then
            if (.not. guest%exchange%is_bulk) call count_delay(loop%numbers, time_steady() - guest%asked_at)
            stays = guest%exchange%stays
            if (allocated(guest%exchange%channel)) call move_alloc(guest%exchange%channel, guest%channel)
            call exchange_free(guest%exchange)
        end if
        if (allocated(guest%channel) .and. .not. loop%is_stopping) then
            guest%step = FOLLOWS
            guest%deadline = loop%now + KEEP_ALIVE
            loop%numbers%followers = loop%numbers%followers + 1
            call set_interest(loop, guest, reads=.true., writes=.false.)
            if (guest%has_finished) call guest_drop(loop, place)
        else if (stays) then
            guest%step = RESTS
            guest%deadline = loop%now + loop%hub%limits%rest
        else
            call leave(loop, place)
        end if
    end subroutine end_answer

    subroutine leave(loop, place)
        !! Closing at once could take the answer from a guest that still sends.
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        type(guest_t), pointer :: guest
        type(status_t) :: status
        integer :: outcome

        guest => loop%guests(place)
        if (allocated(guest%cover)) then
            guest%sealed = ''
            guest%n_sealed = 0
            call guest%cover%finish(guest%sealed)
            call send_some(loop, guest, outcome)
        end if
        call network_finish(guest%connection, status)
        if (guest%has_finished .or. loop%is_stopping .or. .not. status%ok()) then
            call guest_drop(loop, place)
            return
        end if
        guest%step = LEAVES
        guest%deadline = loop%now + LEAVING
        call set_interest(loop, guest, reads=.true., writes=.false.)
    end subroutine leave

    subroutine guest_tell(loop, place, text)
        !! To a guest that follows, or that still gets the beginning.
        type(loop_t), intent(inout), target :: loop
        integer, intent(in) :: place
        character(len=*), intent(in) :: text
        type(guest_t), pointer :: guest
        integer :: outcome

        guest => loop%guests(place)
        if (guest%step /= FOLLOWS) then
            guest%exchange%content = guest%exchange%content//text
            return
        end if
        if (n_unsent(guest) == 0) guest%deadline = loop%now + KEEP_ALIVE
        call say(guest, text)
        outcome = SENT_FAILED
        if (n_unsent(guest) <= loop%hub%limits%unread) call send_some(loop, guest, outcome)
        if (outcome == SENT_FAILED) call guest_drop(loop, place)
    end subroutine guest_tell

end module fortweb_hub_guest
