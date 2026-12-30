module fortweb_body
    !! The body of an HTTP/1.1 message as it arrives, in pieces of any size and
    !! without copies. The bytes stay with the caller, who gets places in them.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortweb_head, only: http_head_t, has_body, CRLF
    implicit none
    private

    public :: body_begin, body_next, body_until_end

    integer, parameter, public :: BODY_NEEDS_MORE = 0, BODY_PIECE = 1, BODY_DONE = 2, BODY_WRONG = 3

    integer, parameter :: LONGEST_LINE = 8192
    integer, parameter :: SIZED = 0, AT_SIZE = 1, IN_CHUNK = 2, AFTER_CHUNK = 3, AT_TRAILER = 4, UNTIL_END = 5

    type, public :: body_t
        integer(int64) :: rest = 0          ! bytes to come, of the chunk if there are chunks
        integer :: trailer = 0              ! bytes of the lines behind the last chunk
        integer, private :: step = SIZED
    end type body_t

contains

    pure subroutine body_begin(body, head, answers, without)
        !! `without` is for the answer to HEAD, which has no body whatever it
        !! says.
        type(body_t), intent(out) :: body
        type(http_head_t), intent(in) :: head
        logical, intent(in) :: answers, without

        if (without) return
        if (answers) then
            if (.not. has_body(head%status)) return
        end if
        if (head%is_chunked) then
            body%step = AT_SIZE
        else if (head%has_size) then
            body%rest = head%size
        else if (answers) then
            body%step = UNTIL_END
        end if
    end subroutine body_begin

    pure logical function body_until_end(body)
        !! Only the end of the connection shows where the body ends.
        type(body_t), intent(in) :: body

        body_until_end = body%step == UNTIL_END
    end function body_until_end

    pure subroutine body_next(body, text, first, last, state, from, to, is_closed)
        !! Of text(first:last), which has not been used, `first` moves behind
        !! what is used now. BODY_PIECE gives text(from:to), and more may
        !! follow. `is_closed` says that nothing more will arrive.
        type(body_t), intent(inout) :: body
        character(len=*), intent(in) :: text
        integer(int64), intent(inout) :: first
        integer(int64), intent(in) :: last
        integer, intent(out) :: state
        integer(int64), intent(out) :: from, to
        logical, intent(in) :: is_closed
        integer :: n

        from = first
        to = first - 1
        do
            state = BODY_NEEDS_MORE
            select case (body%step)
            case (SIZED, IN_CHUNK)
                if (body%rest == 0 .and. body%step == IN_CHUNK) then
                    body%step = AFTER_CHUNK
                    cycle
                end if
                if (body%rest == 0) then
                    state = BODY_DONE
                    return
                end if
                to = min(last, first + body%rest - 1)
                if (to < first) exit
                body%rest = body%rest - (to - first + 1)
                first = to + 1
                state = BODY_PIECE
                return
            case (UNTIL_END)
                to = last
                first = last + 1
                if (to >= from) state = BODY_PIECE
                if (to < from .and. is_closed) state = BODY_DONE
                return
            case (AFTER_CHUNK)
                if (last - first < 1) exit
                state = BODY_WRONG
                if (text(first:first + 1) /= CRLF) return
                first = first + 2
                body%step = AT_SIZE
            case (AT_SIZE, AT_TRAILER)
                call line_length(text(first:min(last, first + LONGEST_LINE + 1)), n, state)
                if (state /= BODY_PIECE) exit
                call read_line(body, text(first:first + n - 1), state)
                first = first + n + 2
                if (state /= BODY_NEEDS_MORE) return
            end select
            from = first
            to = first - 1
        end do
        if (state == BODY_NEEDS_MORE .and. is_closed) state = BODY_WRONG
    end subroutine body_next

    pure subroutine line_length(text, n, state)
        !! Without its end, if that has arrived.
        character(len=*), intent(in) :: text
        integer, intent(out) :: n, state

        n = index(text, CRLF) - 1
        state = BODY_PIECE
        if (n >= 0) return
        state = BODY_NEEDS_MORE
        if (len(text) >= LONGEST_LINE) state = BODY_WRONG
    end subroutine line_length

    pure subroutine read_line(body, line, state)
        !! The size of the next chunk, or a line behind the last one.
        type(body_t), intent(inout) :: body
        character(len=*), intent(in) :: line
        integer, intent(out) :: state

        state = BODY_NEEDS_MORE
        if (body%step == AT_SIZE) then
            body%rest = chunk_size(line)
            if (body%rest < 0) state = BODY_WRONG
            body%step = merge(AT_TRAILER, IN_CHUNK, body%rest == 0)
        else if (len(line) == 0) then
            state = BODY_DONE
        else
            body%trailer = body%trailer + len(line)
            if (body%trailer > LONGEST_LINE) state = BODY_WRONG
        end if
    end subroutine read_line

    pure integer(int64) function chunk_size(line)
        !! Of a line with a hexadecimal number, before an extension.
        character(len=*), intent(in) :: line
        integer :: i, n, digit

        chunk_size = -1
        n = scan(line, '; '//achar(9)) - 1
        if (n < 0) n = len(line)
        if (n < 1 .or. n > 15) return
        if (scan(line, achar(0)//achar(10)//achar(13)) > 0) return
        do i = 1, n
            digit = index('0123456789abcdef0123456789ABCDEF', line(i:i)) - 1
            if (digit < 0) then
                chunk_size = -1
                return
            end if
            chunk_size = 16*max(chunk_size, 0_int64) + modulo(digit, 16)
        end do
    end function chunk_size

end module fortweb_body
