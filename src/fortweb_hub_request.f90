module fortweb_hub_request
    !! From the first byte of a request to the beginning of its answer.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_system, only: time_steady
    use fortweb_body, only: body_begin, body_next, BODY_DONE, BODY_NEEDS_MORE, BODY_PIECE, BODY_WRONG
    use fortweb_exchange, only: exchange_begin, exchange_t
    use fortweb_head, only: head_length, head_parse, http_head_t, CRLF
    use fortweb_hub_send
    use fortweb_hub_state
    use fortweb_message, only: status_phrase
    use fortweb_packing, only: pack_answer
    implicit none
    private

    public :: take_head, take_body, hand_over, do_turn, take_turn

    integer, parameter, public :: WORTH_A_TURN = 65536

contains

    subroutine take_head(loop, guest, has_moved)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        logical, intent(out) :: has_moved
        type(http_head_t) :: head
        integer(int64) :: last
        integer :: n

        has_moved = .true.
        do while (guest%searched == 0 .and. guest%first < len(guest%rest, int64))
            ! some clients send an empty line after a body
            if (guest%rest(guest%first:guest%first + 1) /= CRLF) exit
            guest%first = guest%first + 2
        end do
        last = min(len(guest%rest, int64), guest%first + loop%hub%limits%head_size - 1)
        n = head_length(guest%rest(guest%first:last), guest%searched)
        if (n == 0) then
            guest%searched = int(last - guest%first + 1)
            if (guest%searched >= loop%hub%limits%head_size) then
                call refuse(loop, guest, 431)
            else
                has_moved = .false.
                if (guest%first > last) call use_up(guest)
                if (.not. allocated(guest%rest)) guest%step = RESTS
            end if
            return
        end if
        associate (text => guest%rest(guest%first:guest%first + n - 1))
            call head_parse(text, .false., head)
            if (head%refusal == 0) then
                allocate (guest%exchange)
                call exchange_begin(guest%exchange, text, head)
            end if
        end associate
        guest%first = guest%first + n
        call use_up(guest)
        loop%numbers%requests = loop%numbers%requests + 1
        if (head%refusal == 0) then
            if (guest%exchange%status == 400) head%refusal = 400
        end if
        if (head%refusal /= 0) then
            call refuse(loop, guest, head%refusal)
        else
            call begin_exchange(loop, guest)
        end if
    end subroutine take_head

    subroutine use_up(guest)
        type(guest_t), intent(inout) :: guest

        if (guest%first <= len(guest%rest, int64)) return
        deallocate (guest%rest)
        guest%first = 1
    end subroutine use_up

    subroutine begin_exchange(loop, guest)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest

        associate (exchange => guest%exchange, head => guest%exchange%head)
            exchange%address = guest%address
            exchange%context = loop%hub%context
            exchange%loop = loop%number
            exchange%guest = guest%tag
            exchange%stays = head%stays
            exchange%most_body = loop%hub%limits%body_size
            call body_begin(guest%body, head, .false., .false.)
            guest%n_body = 0
            if (.not. head%is_chunked .and. head%size == 0) then
                exchange%body = ''
                call run_handler(loop, guest)
                return
            end if
            if (associated(loop%hub%early)) call loop%hub%early(exchange)
            if (exchange%status >= 400) then
                ! refused before the body, which is then not read
                exchange%stays = .false.
                call begin_answer(loop, guest)
                return
            end if
            if (head%size > exchange%most_body) then
                call refuse(loop, guest, 413)
                return
            end if
            if (.not. exchange%flow_takes) allocate (character(len=head%size) :: exchange%body)
            if (head%wants_continue .and. .not. allocated(guest%rest)) call go_ahead(loop, guest)
        end associate
        guest%step = READS_BODY
        call mark_progress(loop, guest)
    end subroutine begin_exchange

    subroutine go_ahead(loop, guest)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer :: outcome

        call say(guest, 'HTTP/1.1 100 Continue'//CRLF//CRLF)
        call send_some(loop, guest, outcome)
    end subroutine go_ahead

    subroutine take_body(loop, guest, has_moved)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        logical, intent(out) :: has_moved
        type(exchange_t), pointer :: exchange
        integer(int64) :: from, to
        integer :: state

        exchange => guest%exchange
        has_moved = .true.
        if (exchange%flow_takes .and. .not. allocated(exchange%piece)) exchange%piece = ''
        do
            if (allocated(guest%rest)) then
                call body_next(guest%body, guest%rest, guest%first, len(guest%rest, int64), state, from, to, .false.)
            else
                state = BODY_NEEDS_MORE
                if (guest%body%rest == 0 .and. .not. exchange%head%is_chunked) state = BODY_DONE
            end if
            if (guest%body%rest > exchange%most_body - guest%n_body) then
                call refuse(loop, guest, 413)       ! at once, by the size of the chunk
                return
            end if
            select case (state)
            case (BODY_PIECE)
                if (guest%n_body + to - from + 1 > exchange%most_body) then
                    call refuse(loop, guest, 413)
                    return
                end if
                call take_piece_of_body(guest, from, to)
            case (BODY_WRONG)
                call refuse(loop, guest, 400)
                return
            case (BODY_DONE)
                if (allocated(guest%rest)) call use_up(guest)
                if (.not. exchange%flow_takes) then
                    if (len(exchange%body, int64) > guest%n_body) exchange%body = exchange%body(:guest%n_body)
                    call run_handler(loop, guest)
                else
                    exchange%is_last_piece = .true.
                    call hand_over(loop, guest, TAKE_PIECE)
                end if
                return
            case (BODY_NEEDS_MORE)
                if (allocated(guest%rest)) call use_up(guest)
                has_moved = .false.
                if (.not. exchange%flow_takes) return
                if (len(exchange%piece) < WORTH_A_TURN) return
                has_moved = .true.
                call hand_over(loop, guest, TAKE_PIECE)
                return
            end select
        end do
    end subroutine take_body

    subroutine take_piece_of_body(guest, from, to)
        type(guest_t), intent(inout) :: guest
        integer(int64), intent(in) :: from, to
        integer(int64) :: n

        n = to - from + 1
        associate (exchange => guest%exchange)
            if (exchange%flow_takes) then
                exchange%piece = exchange%piece//guest%rest(from:to)
            else
                call make_room(exchange%body, guest%n_body, guest%n_body + n)
                exchange%body(guest%n_body + 1:guest%n_body + n) = guest%rest(from:to)
            end if
        end associate
        guest%n_body = guest%n_body + n
        call use_up(guest)
    end subroutine take_piece_of_body

    subroutine make_room(body, used, needed)
        character(len=:), allocatable, intent(inout) :: body
        integer(int64), intent(in) :: used, needed
        character(len=:), allocatable :: grown

        if (needed <= len(body, int64)) return
        allocate (character(len=max(needed, 2*used)) :: grown)
        grown(:used) = body(:used)
        call move_alloc(grown, body)
    end subroutine make_room

    ! the program

    subroutine run_handler(loop, guest)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest

        guest%asked_at = time_steady()
        call loop%hub%answer(guest%exchange)
        if (associated(guest%exchange%later)) then
            call hand_over(loop, guest, RUN_LATER)
        else
            call begin_answer(loop, guest)
        end if
    end subroutine run_handler

    subroutine hand_over(loop, guest, turn)
        !! To a worker, or without workers to this thread.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer, intent(in) :: turn
        integer :: most

        guest%deadline = LONGEST
        if (turn == RUN_LATER .or. guest%exchange%in_worker) then
            ! only a new request can be sent away
            most = merge(loop%hub%limits%waiting, huge(1), turn == RUN_LATER)
            if (crew_add(loop%hub%crew, guest%exchange, turn, most)) then
                guest%step = WAITS
                return
            end if
            if (size(loop%hub%crew%threads) > 0 .and. turn == RUN_LATER) then
                loop%numbers%refused = loop%numbers%refused + 1
                call refuse(loop, guest, 503)
                return
            end if
        end if
        guest%exchange%turn = turn
        call do_turn(guest%exchange)
        call take_turn(loop, guest)
    end subroutine hand_over

    subroutine do_turn(exchange)
        !! In a worker or in the loop.
        type(exchange_t), intent(inout) :: exchange

        select case (exchange%turn)
        case (RUN_LATER)
            call exchange%later(exchange)
            call pack_answer(exchange)
            exchange%is_packable = .false.
        case (TAKE_PIECE)
            call exchange%flow%take(exchange%piece, exchange%is_last_piece)
            deallocate (exchange%piece)
        case (GIVE_PIECE)
            call exchange%flow%give(exchange%piece, exchange%is_last_piece, exchange%has_failed)
        end select
    end subroutine do_turn

    subroutine take_turn(loop, guest)
        !! After `do_turn`.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest

        select case (guest%exchange%turn)
        case (RUN_LATER)
            call begin_answer(loop, guest)
        case (TAKE_PIECE)
            guest%step = READS_BODY
            call mark_progress(loop, guest)
            if (.not. guest%exchange%is_last_piece) return
            guest%exchange%is_last_piece = .false.
            call run_handler(loop, guest)
        case (GIVE_PIECE)
            guest%step = WRITES
            if (guest%exchange%has_failed) return
            call piece_arrived(guest)
            call mark_progress(loop, guest)
        end select
    end subroutine take_turn

    ! the answer

    subroutine begin_answer(loop, guest)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest

        guest%step = WRITES
        call pack_answer(guest%exchange)
        call answer_begin(loop, guest)
    end subroutine begin_answer

    subroutine refuse(loop, guest, status)
        !! For the hub itself. The connection ends, since what follows is not
        !! understood.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer, intent(in) :: status
        character(len=3) :: number

        call exchange_free(guest%exchange)
        write (number, '(i3)') status
        call say(guest, 'HTTP/1.1 '//number//' '//trim(status_phrase(status))//CRLF//'Date: '//loop%date//CRLF// &
            'Content-Length: 0'//CRLF//'Connection: close'//CRLF//CRLF)
        guest%step = WRITES
        call mark_progress(loop, guest)
    end subroutine refuse

end module fortweb_hub_request
