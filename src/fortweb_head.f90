module fortweb_head
    !! The head of an HTTP/1.1 message: its first line, its header lines and
    !! what they say about the body and the connection. It is read once and
    !! strictly, since two programs that read a message differently can be made
    !! to take a part of its body for the next request.
    !!
    !! The text itself stays with the caller. A head only has places in it.
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: head_length, head_parse, head_find, same_word, decimal, has_body, list_has

    integer, parameter, public :: MOST_LINES = 128, BAD_ANSWER = 502
    character(len=2), parameter, public :: CRLF = achar(13)//achar(10)
    character(len=*), parameter, public :: DIGITS = '0123456789'
    character(len=*), parameter, public :: NAME_LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'// &
        DIGITS//"!#$%&'*+-.^_`|~"
    character(len=*), parameter :: BLANKS = ' '//achar(9)

    type, public :: span_t
        integer :: first = 1, last = 0
    end type span_t

    type, public :: http_head_t
        integer :: refusal = 0              ! what a server answers to a wrong head, 0 for a good one
        integer :: status = 0               ! of an answer
        type(span_t) :: method, target      ! of a request
        integer :: n = 0                    ! header lines
        type(span_t) :: names(MOST_LINES), values(MOST_LINES)
        integer(int64) :: size = 0          ! of the body
        logical :: has_size = .false., is_chunked = .false.
        logical :: stays = .false.          ! the connection goes on after the message
        logical :: wants_continue = .false. ! the client waits for "100 Continue"
    end type http_head_t

contains

    pure integer function head_length(text, searched)
        !! With the empty line at its end, 0 if that has not arrived. `searched`
        !! characters were looked at before.
        character(len=*), intent(in) :: text
        integer, intent(in) :: searched
        integer :: from

        from = max(1, searched - 2)
        head_length = 0
        if (from > len(text)) return
        head_length = index(text(from:), CRLF//CRLF)
        if (head_length > 0) head_length = from + head_length + 2
    end function head_length

    pure subroutine head_parse(text, answers, head)
        !! `text` ends with the empty line. `answers` says which of the two
        !! kinds of first lines is expected.
        character(len=*), intent(in) :: text
        logical, intent(in) :: answers
        type(http_head_t), intent(out) :: head
        integer :: at, n
        logical :: is_old

        n = index(text, CRLF) - 1
        if (answers) then
            call read_status_line(text(:n), head, is_old)
        else
            call read_request_line(text(:n), head, is_old)
        end if
        if (head%refusal /= 0) return
        head%stays = .not. is_old
        at = n + 3
        do
            n = index(text(at:), CRLF) - 1
            if (n <= 0) exit
            call read_line(text, at, at + n - 1, is_old, head)
            if (head%refusal /= 0) return
            at = at + n + 2
        end do
        ! otherwise the two sides could disagree about where the next message begins
        if (head%is_chunked .and. head%has_size) head%refusal = 400
    end subroutine head_parse

    pure subroutine read_line(text, first, last, is_old, head)
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        logical, intent(in) :: is_old
        type(http_head_t), intent(inout) :: head
        integer :: colon, k
        type(span_t) :: value

        colon = index(text(first:last), ':')
        head%refusal = 400
        if (colon < 2) return
        if (verify(text(first:first + colon - 2), NAME_LETTERS) > 0) return
        if (scan(text(first:last), achar(0)//achar(10)//achar(13)) > 0) return
        head%refusal = 431
        if (head%n == MOST_LINES) return
        head%refusal = 0
        value = span_t(first + colon, last)
        k = verify(text(value%first:last), BLANKS)
        if (k == 0) then
            value%last = value%first - 1
        else
            value%first = value%first + k - 1
            value%last = value%first + verify(text(value%first:last), BLANKS, back=.true.) - 1
        end if
        head%n = head%n + 1
        head%names(head%n) = span_t(first, first + colon - 2)
        head%values(head%n) = value
        call read_meaning(text(first:first + colon - 2), text(value%first:value%last), is_old, head)
    end subroutine read_line

    pure subroutine read_meaning(name, value, is_old, head)
        character(len=*), intent(in) :: name, value
        logical, intent(in) :: is_old
        type(http_head_t), intent(inout) :: head
        integer(int64) :: number

        select case (len(name))
        case (14)
            if (.not. same_word(name, 'content-length')) return
            number = decimal(value)
            if (number < 0 .or. (head%has_size .and. number /= head%size)) head%refusal = 400
            head%size = number
            head%has_size = .true.
        case (17)
            if (.not. same_word(name, 'transfer-encoding')) return
            if (.not. same_word(value, 'chunked') .or. head%is_chunked) head%refusal = 501
            if (is_old) head%refusal = 400
            head%is_chunked = .true.
        case (10)
            if (.not. same_word(name, 'connection')) return
            if (list_has(value, 'close')) head%stays = .false.
            if (is_old .and. list_has(value, 'keep-alive')) head%stays = .true.
        case (6)
            if (same_word(name, 'expect')) head%wants_continue = same_word(value, '100-continue')
        end select
    end subroutine read_meaning

    pure subroutine read_request_line(line, head, is_old)
        character(len=*), intent(in) :: line
        type(http_head_t), intent(inout) :: head
        logical, intent(out) :: is_old
        integer :: first, second

        is_old = .false.
        head%refusal = 400
        first = index(line, ' ')
        second = index(line, ' ', back=.true.)
        if (first < 2 .or. second <= first + 1) return
        head%method = span_t(1, first - 1)
        head%target = span_t(first + 1, second - 1)
        if (verify(line(:first - 1), NAME_LETTERS) > 0) return
        if (scan(line(first + 1:second - 1), BLANKS//achar(0)//CRLF) > 0) return
        is_old = line(second + 1:) == 'HTTP/1.0'
        head%refusal = 0
        if (.not. is_old .and. line(second + 1:) /= 'HTTP/1.1') head%refusal = 505
    end subroutine read_request_line

    pure subroutine read_status_line(line, head, is_old)
        character(len=*), intent(in) :: line
        type(http_head_t), intent(inout) :: head
        logical, intent(out) :: is_old
        integer(int64) :: status

        is_old = .false.
        status = -1
        if (len(line) >= 12) then
            is_old = line(:9) == 'HTTP/1.0 '
            if (is_old .or. line(:9) == 'HTTP/1.1 ') status = decimal(line(10:12))
            if (len(line) > 12) then
                if (line(13:13) /= ' ') status = -1
            end if
        end if
        head%status = int(status)
        if (status < 100) head%refusal = BAD_ANSWER
    end subroutine read_status_line

    pure integer function head_find(text, head, name) result(k)
        !! Number of the first line with this name, 0 if there is none.
        character(len=*), intent(in) :: text, name
        type(http_head_t), intent(in) :: head

        do k = 1, head%n
            if (same_word(text(head%names(k)%first:head%names(k)%last), name)) return
        end do
        k = 0
    end function head_find

    pure logical function same_word(a, b)
        !! Without regard to capitals.
        character(len=*), intent(in) :: a, b
        integer :: i

        same_word = .false.
        if (len(a) /= len(b)) return
        do i = 1, len(a)
            if (small(a(i:i)) /= small(b(i:i))) return
        end do
        same_word = .true.
    end function same_word

    pure integer function small(letter)
        character(len=1), intent(in) :: letter

        small = iachar(letter)
        if (small >= 65 .and. small <= 90) small = small + 32
    end function small

    pure logical function list_has(list, word)
        !! Whether the word is one of those between commas, before a semicolon.
        character(len=*), intent(in) :: list, word
        integer :: first, last, end_of_word

        list_has = .false.
        first = 1
        do while (first <= len(list))
            last = index(list(first:), ',')
            last = merge(len(list), first + last - 2, last == 0)
            end_of_word = scan(list(first:last), ';')
            end_of_word = merge(last, first + end_of_word - 2, end_of_word == 0)
            if (same_word(trim(adjustl(list(first:end_of_word))), word)) list_has = .true.
            first = last + 2
        end do
    end function list_has

    pure integer(int64) function decimal(text)
        !! -1 for anything but digits, and for more than 18 of them.
        character(len=*), intent(in) :: text
        integer :: i

        decimal = -1
        if (len(text) < 1 .or. len(text) > 18 .or. verify(text, DIGITS) > 0) return
        decimal = 0
        do i = 1, len(text)
            decimal = 10*decimal + iachar(text(i:i)) - 48
        end do
    end function decimal

    pure logical function has_body(status)
        !! Whether an answer with this status has one, unless it answers HEAD.
        integer, intent(in) :: status

        has_body = status >= 200 .and. status /= 204 .and. status /= 304
    end function has_body

end module fortweb_head
