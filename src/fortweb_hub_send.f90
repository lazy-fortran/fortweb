module fortweb_hub_send
    !! Answers on their way out: the head first, then the content or the pieces
    !! of a flow, as much as the system takes.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_ready, only: network_send_now, ready_change
    use fortstd_status, only: status_t
    use fortweb_exchange, only: exchange_t
    use fortweb_head, only: has_body, CRLF
    use fortweb_hub_state
    use fortweb_message, only: status_phrase
    implicit none
    private

    public :: answer_begin, send_some, say, piece_arrived, set_interest, mark_progress, n_unsent

    integer, parameter, public :: SENT_ALL = 0, SENT_PART = 1, SENT_FAILED = 2, NEEDS_PIECE = 3
    integer(int64), parameter :: WORTH_A_DEADLINE = 65536

contains

    subroutine answer_begin(loop, guest)
        !! Writes the head of the answer that the exchange has. `send_some`
        !! sends it.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        type(exchange_t), pointer :: exchange
        character(len=20) :: number
        integer(int64) :: size

        exchange => guest%exchange
        if (loop%is_stopping) exchange%stays = .false.
        if (.not. associated(exchange%shared) .and. .not. allocated(exchange%content)) exchange%content = ''
        write (number, '(i0)') exchange%status
        guest%n_out = 0
        guest%n_content = 0
        guest%is_chunked = .false.
        ! in one allocation, since most answers are short
        guest%out = 'HTTP/1.1 '//trim(number)//' '//trim(status_phrase(exchange%status))//CRLF//'Date: '//loop%date// &
            CRLF//exchange%lines
        if (allocated(exchange%channel)) then
            exchange%stays = .false.
            guest%out = guest%out//'Content-Type: text/event-stream'//CRLF//'Cache-Control: no-store'//CRLF// &
                'X-Accel-Buffering: no'//CRLF
        else if (has_body(exchange%status)) then
            size = content_size(exchange)
            if (exchange%flow_gives) size = exchange%flow_size
            guest%is_chunked = size < 0 .and. .not. exchange%head%is_old
            if (size >= 0) then
                write (number, '(i0)') size
                guest%out = guest%out//'Content-Length: '//trim(number)//CRLF
            else if (guest%is_chunked) then
                guest%out = guest%out//'Transfer-Encoding: chunked'//CRLF
            else
                exchange%stays = .false.
            end if
        end if
        if (.not. exchange%stays) guest%out = guest%out//'Connection: close'//CRLF
        if (exchange%stays .and. exchange%head%is_old) guest%out = guest%out//'Connection: keep-alive'//CRLF
        guest%out = guest%out//CRLF
        if (.not. sends_content(exchange)) then
            guest%n_content = content_size(exchange)
            exchange%flow_gives = .false.
        end if
        call mark_progress(loop, guest)
    end subroutine answer_begin

    logical function sends_content(exchange)
        type(exchange_t), intent(in) :: exchange

        associate (method => exchange%head_text(exchange%head%method%first:exchange%head%method%last))
            sends_content = has_body(exchange%status) .and. method /= 'HEAD'
        end associate
    end function sends_content

    pure integer(int64) function content_size(exchange)
        type(exchange_t), intent(in) :: exchange

        content_size = 0
        if (associated(exchange%shared)) then
            content_size = len(exchange%shared, int64)
        else if (allocated(exchange%content)) then
            content_size = len(exchange%content, int64)
        end if
    end function content_size

    subroutine send_some(loop, guest, outcome)
        !! SENT_ALL when there is nothing left of the answer. SENT_PART says
        !! that the other side has to read first, and the system will tell.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer, intent(out) :: outcome
        type(status_t) :: status
        integer(int64) :: sent, n
        logical :: is_direct

        do
            call fill(loop, guest, n, is_direct, status)
            outcome = SENT_FAILED
            if (.not. status%ok()) return
            if (n == 0) exit
            if (allocated(guest%sealed)) then
                call network_send_now(guest%connection, guest%sealed(guest%n_sealed + 1:), sent, status)
            else if (.not. is_direct) then
                call network_send_now(guest%connection, loop%out(:n), sent, status)
            else if (associated(guest%exchange%shared)) then
                call network_send_now(guest%connection, &
                    guest%exchange%shared(guest%n_content + 1:guest%n_content + n), sent, status)
            else
                call network_send_now(guest%connection, &
                    guest%exchange%content(guest%n_content + 1:guest%n_content + n), sent, status)
            end if
            if (.not. status%ok()) return
            call note_sent(loop, guest, sent)
            if (sent < n) then
                call set_interest(loop, guest, reads=guest%reads, writes=.true.)
                outcome = SENT_PART
                return
            end if
        end do
        if (guest%writes) call set_interest(loop, guest, reads=guest%reads, writes=.false.)
        outcome = SENT_ALL
        if (associated(guest%exchange)) then
            if (guest%exchange%flow_gives .and. .not. guest%exchange%is_last_piece) outcome = NEEDS_PIECE
        end if
    end subroutine send_some

    subroutine fill(loop, guest, n, is_direct, status)
        !! The next `n` bytes for the system, which are in `guest%sealed`, in
        !! `loop%out` or, `is_direct`, in the content itself.
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer(int64), intent(out) :: n
        logical, intent(out) :: is_direct
        type(status_t), intent(out) :: status
        integer(int64) :: more

        is_direct = .false.
        n = 0
        if (allocated(guest%sealed)) then
            n = len(guest%sealed, int64) - guest%n_sealed
            if (n > 0) return
            deallocate (guest%sealed)
        end if
        if (allocated(guest%out)) then
            n = min(len(guest%out, int64) - guest%n_out, int(BUFFER_ROOM, int64))
            loop%out(:n) = guest%out(guest%n_out + 1:guest%n_out + n)
        end if
        more = 0
        if (associated(guest%exchange)) more = content_size(guest%exchange) - guest%n_content
        is_direct = n == 0 .and. more > 0 .and. .not. allocated(guest%cover)
        if (is_direct) then
            n = more
            return
        end if
        more = min(more, BUFFER_ROOM - n)
        if (more > 0) then
            if (associated(guest%exchange%shared)) then
                loop%out(n + 1:n + more) = guest%exchange%shared(guest%n_content + 1:guest%n_content + more)
            else
                loop%out(n + 1:n + more) = guest%exchange%content(guest%n_content + 1:guest%n_content + more)
            end if
            n = n + more
        end if
        if (n == 0 .or. .not. allocated(guest%cover)) return
        guest%sealed = ''
        guest%n_sealed = 0
        call guest%cover%seal(loop%out(:n), guest%sealed, status)
        call pass(guest, n)
        n = len(guest%sealed, int64)
    end subroutine fill

    subroutine pass(guest, n)
        !! These plain bytes are done.
        type(guest_t), intent(inout) :: guest
        integer(int64), intent(in) :: n
        integer(int64) :: of_out

        of_out = 0
        if (allocated(guest%out)) of_out = min(n, len(guest%out, int64) - guest%n_out)
        guest%n_out = guest%n_out + of_out
        guest%n_content = guest%n_content + n - of_out
        if (.not. allocated(guest%out)) return
        if (guest%n_out == len(guest%out, int64)) then
            deallocate (guest%out)
            guest%n_out = 0
        end if
    end subroutine pass

    subroutine note_sent(loop, guest, sent)
        type(loop_t), intent(inout) :: loop
        type(guest_t), intent(inout) :: guest
        integer(int64), intent(in) :: sent

        loop%numbers%sent = loop%numbers%sent + sent
        if (allocated(guest%sealed)) then
            guest%n_sealed = guest%n_sealed + sent
        else
            call pass(guest, sent)
        end if
        guest%progress = guest%progress + sent
        if (guest%progress >= WORTH_A_DEADLINE) call mark_progress(loop, guest)
    end subroutine note_sent

    subroutine mark_progress(loop, guest)
        type(loop_t), intent(in) :: loop
        type(guest_t), intent(inout) :: guest

        guest%progress = 0
        guest%deadline = loop%now + loop%hub%limits%progress
    end subroutine mark_progress

    subroutine say(guest, text)
        !! Adds to what is sent. The content of the exchange comes after it.
        type(guest_t), intent(inout) :: guest
        character(len=*), intent(in) :: text

        if (allocated(guest%out)) then
            guest%out = guest%out(guest%n_out + 1:)//text
        else
            guest%out = text
        end if
        guest%n_out = 0
    end subroutine say

    pure integer(int64) function n_unsent(guest) result(n)
        !! Bytes that wait in `out`.
        type(guest_t), intent(in) :: guest

        n = 0
        if (allocated(guest%out)) n = len(guest%out, int64) - guest%n_out
        if (allocated(guest%sealed)) n = n + len(guest%sealed, int64) - guest%n_sealed
    end function n_unsent

    subroutine piece_arrived(guest)
        !! Puts a piece of the flow where it is sent from.
        type(guest_t), intent(inout) :: guest
        character(len=16) :: size

        associate (exchange => guest%exchange)
            if (.not. guest%is_chunked) then
                call move_alloc(exchange%piece, guest%out)
                guest%n_out = 0
                return
            end if
            guest%n_out = 0
            guest%out = ''
            if (len(exchange%piece) > 0) then
                write (size, '(z0)') len(exchange%piece, int64)
                guest%out = trim(size)//CRLF//exchange%piece//CRLF
            end if
            if (exchange%is_last_piece) guest%out = guest%out//'0'//CRLF//CRLF
            deallocate (exchange%piece)
        end associate
    end subroutine piece_arrived

    subroutine set_interest(loop, guest, reads, writes)
        type(loop_t), intent(in) :: loop
        type(guest_t), intent(inout) :: guest
        logical, intent(in) :: reads, writes
        type(status_t) :: ignored

        if ((guest%reads .eqv. reads) .and. (guest%writes .eqv. writes)) return
        guest%reads = reads
        guest%writes = writes
        call ready_change(loop%inbox%ready, guest%connection, guest%tag, ignored, reads=reads, writes=writes)
    end subroutine set_interest

end module fortweb_hub_send
