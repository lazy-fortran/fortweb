module fortweb_message
    !! HTTP/1.1 messages as texts, for clients and servers, without any call to
    !! the system. The bytes of a connection go into a parser as they arrive,
    !! in pieces of any size, and whole messages come out.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_string, only: str, string_list_t, to_lower
    implicit none
    private

    public :: request_text, answer_text, status_phrase

    integer, parameter, public :: PARSER_NEEDS_MORE = 0, PARSER_HAS_MESSAGE = 1, PARSER_REFUSES = 2

    type, public :: http_message_t
        character(len=:), allocatable :: method, target     ! of a request
        integer :: status = 0                               ! of an answer
        type(string_list_t) :: names, values                ! header lines, names in small letters
        character(len=:), allocatable :: body
        logical :: is_last = .false.                        ! the connection ends with it
    contains
        procedure :: header => message_header
        procedure :: set => message_set
    end type http_message_t

    type, public :: http_parser_t
        integer(int64) :: most_body = 1048576               ! bytes, more is refused
        integer :: most_head = 65536
        logical :: answers = .false.                        ! reads answers, not requests
        logical :: without_body = .false.                   ! the next answer has none, as after HEAD
        integer :: status = 0                               ! after a refusal: what a server answers
        logical :: wants_continue = .false.                 ! the client waits for "100 Continue"
        character(len=:), allocatable, private :: buffer
        integer(int64), private :: first = 1, last = 0      ! bytes in it that are not used yet
        integer, private :: step = 0
        integer(int64), private :: rest = 0                 ! bytes of the body or chunk to come
        integer(int64), private :: n_body = 0, searched = 0
        type(http_message_t), private :: message
    contains
        procedure :: add => parser_add
        procedure :: next => parser_next
        procedure :: finish => parser_finish
        procedure :: take => parser_take
        procedure :: waiting => parser_waiting
    end type http_parser_t

    integer, parameter :: AT_HEAD = 0, AT_BODY = 1, AT_CHUNK_SIZE = 2, AT_CHUNK = 3, AT_CHUNK_END = 4, &
        AT_TRAILER = 5, UNTIL_END = 6, REFUSED = 7
    character(len=2), parameter :: CRLF = achar(13)//achar(10)
    character(len=*), parameter :: BLANKS = ' '//achar(9)
    character(len=*), parameter :: DIGITS = '0123456789'
    character(len=*), parameter :: NAME_LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'// &
        DIGITS//"!#$%&'*+-.^_`|~"

contains

    ! writing

    subroutine request_text(message, host, text)
        !! `host` is the name of the server, with its port unless that is 80.
        !! GET and "/" stand for a method and a target that are not there.
        type(http_message_t), intent(in) :: message
        character(len=*), intent(in) :: host
        character(len=:), allocatable, intent(out) :: text

        text = 'GET '
        if (allocated(message%method)) text = message%method//' '
        if (allocated(message%target)) then
            text = text//message%target
        else
            text = text//'/'
        end if
        text = text//' HTTP/1.1'//CRLF//'Host: '//host//CRLF
        call add_rest(message, .true., text)
    end subroutine request_text

    subroutine answer_text(message, text, without_body)
        !! `without_body` is for the answer to HEAD, which still tells the size.
        type(http_message_t), intent(in) :: message
        character(len=:), allocatable, intent(out) :: text
        logical, intent(in), optional :: without_body
        logical :: with_body

        with_body = .true.
        if (present(without_body)) with_body = .not. without_body
        text = 'HTTP/1.1 '//str(message%status)//' '//status_phrase(message%status)//CRLF
        call add_rest(message, with_body, text)
    end subroutine answer_text

    subroutine add_rest(message, with_body, text)
        type(http_message_t), intent(in) :: message
        logical, intent(in) :: with_body
        character(len=:), allocatable, intent(inout) :: text
        character(len=20) :: number     ! `str` is not for several threads, see README.md
        integer :: i

        do i = 1, message%names%n
            text = text//message%names%items(i)%s//': '//message%values%items(i)%s//CRLF
        end do
        if (message%is_last) text = text//'Connection: close'//CRLF
        if (message%status == 0 .or. has_body(message%status)) then
            if (allocated(message%body)) then
                write (number, '(i0)') len(message%body, int64)
                text = text//'Content-Length: '//trim(number)//CRLF//CRLF
                if (with_body) call append(text, message%body)
                return
            end if
            text = text//'Content-Length: 0'//CRLF
        end if
        text = text//CRLF
    end subroutine add_rest

    subroutine append(text, more)
        !! Without a temporary, which LLVM Flang puts on the stack: a body can
        !! be larger than that.
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), intent(in) :: more
        character(len=:), allocatable :: whole
        integer(int64) :: n

        n = len(text, int64)
        allocate (character(len=n + len(more, int64)) :: whole)
        whole(:n) = text
        whole(n + 1:) = more
        call move_alloc(whole, text)
    end subroutine append

    pure logical function has_body(status)
        integer, intent(in) :: status

        has_body = status >= 200 .and. status /= 204 .and. status /= 304
    end function has_body

    function message_header(self, name) result(value)
        !! Empty if there is no such line. The name is written in small letters.
        class(http_message_t), intent(in) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: value
        integer :: i

        value = ''
        do i = 1, self%names%n
            if (self%names%items(i)%s /= name) cycle
            value = self%values%items(i)%s
            return
        end do
    end function message_header

    subroutine message_set(self, name, value)
        !! Adds a header line. A line feed in it would begin another line, so
        !! everything from there on is left out.
        class(http_message_t), intent(inout) :: self
        character(len=*), intent(in) :: name, value
        integer :: n

        n = scan(value, achar(13)//achar(10)//achar(0)) - 1
        if (n < 0) n = len(value)
        call self%names%push(name)
        call self%values%push(value(:n))
    end subroutine message_set

    ! reading

    subroutine parser_add(self, text)
        class(http_parser_t), intent(inout) :: self
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: grown
        integer(int64) :: used, n, direct

        direct = 0
        if (self%step == AT_BODY .and. self%first > self%last) then
            ! the common case of a long body: straight to its place
            direct = min(len(text, int64), self%rest)
            self%message%body(self%n_body + 1:self%n_body + direct) = text(:direct)
            self%n_body = self%n_body + direct
            self%rest = self%rest - direct
        end if
        n = len(text, int64) - direct
        if (n == 0) return
        if (.not. allocated(self%buffer)) allocate (character(len=max(65536_int64, n)) :: self%buffer)
        used = self%last - self%first + 1
        if (self%last + n > len(self%buffer, int64)) then
            if (used + n > len(self%buffer, int64)) then
                allocate (character(len=2*(used + n)) :: grown)
                grown(:used) = self%buffer(self%first:self%last)
                call move_alloc(grown, self%buffer)
            else
                self%buffer(:used) = self%buffer(self%first:self%last)
            end if
            self%first = 1
            self%last = used
        end if
        self%buffer(self%last + 1:self%last + n) = text(direct + 1:)
        self%last = self%last + n
    end subroutine parser_add

    subroutine parser_next(self, message, state)
        !! The next whole message. Call it until it needs more, since several
        !! can arrive at once.
        class(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(out) :: message
        integer, intent(out) :: state
        type(http_message_t) :: empty
        integer(int64) :: n, size

        do
            select case (self%step)
            case (AT_HEAD)
                n = head_length(self)
                if (n == 0) then
                    if (self%last - self%first + 1 > self%most_head) call refuse(self, 431)
                    if (self%step /= REFUSED) exit
                    cycle
                end if
                call read_head(self, self%buffer(self%first:self%first + n - 1))
                self%first = self%first + n
                self%searched = 0
            case (AT_BODY)
                call move_body(self)
                if (self%rest > 0) exit
                if (self%answers .and. self%message%status/100 == 1 .and. self%message%status /= 101) then
                    ! "go on" and hints come before the answer
                    self%message = empty
                    self%step = AT_HEAD
                    cycle
                end if
                if (self%n_body < len(self%message%body, int64)) self%message%body = self%message%body(:self%n_body)
                call give(self, message)
                state = PARSER_HAS_MESSAGE
                return
            case (AT_CHUNK_SIZE)
                n = line_length(self)
                if (n < 0) exit
                size = chunk_size(self%buffer(self%first:self%first + n - 1))
                self%first = self%first + n + 2
                if (size < 0) then
                    call refuse(self, 400)
                else if (size > self%most_body - self%n_body) then
                    call refuse(self, 413)
                else if (size == 0) then
                    self%step = AT_TRAILER
                else
                    call make_room(self%message%body, self%n_body, self%n_body + size)
                    self%rest = size
                    self%step = AT_CHUNK
                end if
            case (AT_CHUNK)
                call move_body(self)
                if (self%rest > 0) exit
                self%step = AT_CHUNK_END
            case (AT_CHUNK_END)
                if (self%last - self%first + 1 < 2) exit
                self%step = AT_CHUNK_SIZE
                if (self%buffer(self%first:self%first + 1) /= CRLF) call refuse(self, 400)
                self%first = self%first + 2
            case (AT_TRAILER)
                n = line_length(self)
                if (n < 0) exit
                self%first = self%first + n + 2
                if (n > 0 .or. self%step == REFUSED) cycle
                self%message%body = self%message%body(:self%n_body)
                call give(self, message)
                state = PARSER_HAS_MESSAGE
                return
            case (UNTIL_END)
                n = self%last - self%first + 1
                if (n > self%most_body - self%n_body) then
                    call refuse(self, 413)
                    cycle
                end if
                call make_room(self%message%body, self%n_body, self%n_body + n)
                self%rest = n
                call move_body(self)
                exit
            case (REFUSED)
                state = PARSER_REFUSES
                return
            end select
        end do
        state = PARSER_NEEDS_MORE
    end subroutine parser_next

    subroutine parser_finish(self, message, state)
        !! The other side has closed the connection. An answer without a size
        !! ends here. PARSER_NEEDS_MORE means that nothing was cut.
        class(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(out) :: message
        integer, intent(out) :: state

        call self%next(message, state)
        if (state /= PARSER_NEEDS_MORE) return
        if (self%step == UNTIL_END) then
            self%message%body = self%message%body(:self%n_body)
            call give(self, message)
            state = PARSER_HAS_MESSAGE
        else if (self%step /= AT_HEAD .or. self%first <= self%last) then
            call refuse(self, 400)
            state = PARSER_REFUSES
        end if
    end subroutine parser_finish

    subroutine parser_take(self, status, text)
        !! What has arrived of an answer that goes on, such as a stream of
        !! events, without what was taken before. Call it after `next`. The
        !! status is 0 until the head is complete.
        class(http_parser_t), intent(inout) :: self
        integer, intent(out) :: status
        character(len=:), allocatable, intent(out) :: text

        status = 0
        text = ''
        if (self%step == AT_HEAD .or. self%step == REFUSED) return
        status = self%message%status
        text = self%message%body(:self%n_body)
        self%n_body = 0
    end subroutine parser_take

    pure integer(int64) function parser_waiting(self)
        !! Bytes that were added and not yet used.
        class(http_parser_t), intent(in) :: self

        parser_waiting = self%last - self%first + 1
    end function parser_waiting

    subroutine give(self, message)
        type(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(inout) :: message
        type(http_message_t) :: empty

        message%status = self%message%status
        message%is_last = self%message%is_last
        message%names = self%message%names
        message%values = self%message%values
        if (allocated(self%message%method)) call move_alloc(self%message%method, message%method)
        if (allocated(self%message%target)) call move_alloc(self%message%target, message%target)
        call move_alloc(self%message%body, message%body)
        self%message = empty
        self%n_body = 0
        self%without_body = .false.
        self%wants_continue = .false.
        self%step = AT_HEAD
    end subroutine give

    subroutine refuse(self, status)
        type(http_parser_t), intent(inout) :: self
        integer, intent(in) :: status

        self%step = REFUSED
        self%status = status
    end subroutine refuse

    integer(int64) function head_length(self)
        !! With the empty line at its end, 0 if that has not arrived.
        type(http_parser_t), intent(inout) :: self
        integer(int64) :: from

        head_length = 0
        if (.not. allocated(self%buffer)) return
        do while (self%last - self%first >= 1 .and. self%searched == 0)
            ! some clients send an empty line after a body
            if (self%buffer(self%first:self%first + 1) /= CRLF) exit
            self%first = self%first + 2
        end do
        from = self%first + max(0_int64, self%searched - 3)
        if (from > self%last) return
        head_length = index(self%buffer(from:self%last), CRLF//CRLF, kind=int64)
        if (head_length > 0) then
            head_length = from - self%first + head_length + 3
        else
            self%searched = self%last - self%first + 1
        end if
    end function head_length

    integer(int64) function line_length(self)
        !! Without its end, -1 if that has not arrived. A line that is too long
        !! is refused.
        type(http_parser_t), intent(inout) :: self

        line_length = -1
        if (self%first > self%last) return
        line_length = index(self%buffer(self%first:min(self%last, self%first + 8191)), CRLF, kind=int64) - 1
        if (line_length < 0 .and. self%last - self%first >= 8191) then
            call refuse(self, 400)
            line_length = 0
        end if
    end function line_length

    subroutine move_body(self)
        type(http_parser_t), intent(inout) :: self
        integer(int64) :: n

        n = min(self%rest, self%last - self%first + 1)
        if (n <= 0) return
        self%message%body(self%n_body + 1:self%n_body + n) = self%buffer(self%first:self%first + n - 1)
        self%n_body = self%n_body + n
        self%first = self%first + n
        self%rest = self%rest - n
    end subroutine move_body

    subroutine make_room(body, used, needed)
        character(len=:), allocatable, intent(inout) :: body
        integer(int64), intent(in) :: used, needed
        character(len=:), allocatable :: grown

        if (needed <= len(body, int64)) return
        allocate (character(len=max(needed, 2*used)) :: grown)
        grown(:used) = body(:used)
        call move_alloc(grown, body)
    end subroutine make_room

    subroutine read_head(self, head)
        type(http_parser_t), intent(inout) :: self
        character(len=*), intent(in) :: head
        integer(int64) :: size
        integer :: at, n
        logical :: is_chunked, has_size, is_old, stays

        self%step = AT_HEAD
        self%message%body = ''
        n = index(head, CRLF) - 1
        if (self%answers) then
            call read_status_line(self, head(:n), is_old)
        else
            call read_request_line(self, head(:n), is_old)
        end if
        if (self%step == REFUSED) return
        is_chunked = .false.
        has_size = .false.
        stays = .not. is_old
        size = 0
        at = n + 3
        do
            n = index(head(at:), CRLF) - 1
            if (n <= 0) exit
            call read_line(head(at:at + n - 1))
            if (self%step == REFUSED) return
            at = at + n + 2
        end do
        self%message%is_last = .not. stays
        if (is_chunked .and. has_size) then
            ! the two sides could disagree about where the next message begins
            call refuse(self, 400)
        else if (self%answers .and. (self%without_body .or. .not. has_body(self%message%status))) then
            self%rest = 0
            self%step = AT_BODY
        else if (is_chunked) then
            self%step = AT_CHUNK_SIZE
        else if (size > self%most_body) then
            call refuse(self, 413)
        else if (self%answers .and. .not. has_size) then
            self%message%is_last = .true.
            self%step = UNTIL_END
        else
            self%rest = size
            deallocate (self%message%body)
            allocate (character(len=size) :: self%message%body)
            self%step = AT_BODY
        end if

    contains

        subroutine read_line(line)
            character(len=*), intent(in) :: line
            character(len=:), allocatable :: name, value
            integer(int64) :: number
            integer :: colon

            colon = index(line, ':')
            if (colon < 2) then
                call refuse(self, 400)
                return
            end if
            if (verify(line(:colon - 1), NAME_LETTERS) > 0 .or. scan(line, achar(0)//achar(10)//achar(13)) > 0) then
                call refuse(self, 400)
                return
            end if
            name = to_lower(line(:colon - 1))
            call remove_blanks(line(colon + 1:), value)
            select case (name)
            case ('content-length')
                number = decimal(value)
                if (number < 0 .or. (has_size .and. number /= size)) then
                    call refuse(self, 400)
                    return
                end if
                size = number
                has_size = .true.
            case ('transfer-encoding')
                if (to_lower(value) /= 'chunked' .or. is_chunked) then
                    call refuse(self, 501)
                    return
                end if
                is_chunked = .true.
            case ('connection')
                if (index(to_lower(value), 'close') > 0) stays = .false.
                if (is_old .and. index(to_lower(value), 'keep-alive') > 0) stays = .true.
            case ('expect')
                self%wants_continue = to_lower(value) == '100-continue'
            end select
            call self%message%names%push(name)
            call self%message%values%push(value)
        end subroutine read_line
    end subroutine read_head

    subroutine read_request_line(self, line, is_old)
        type(http_parser_t), intent(inout) :: self
        character(len=*), intent(in) :: line
        logical, intent(out) :: is_old
        integer :: first, second

        first = index(line, ' ')
        second = index(line, ' ', back=.true.)
        is_old = .false.
        if (first < 2 .or. second <= first + 1) then
            call refuse(self, 400)
            return
        end if
        is_old = line(second + 1:) == 'HTTP/1.0'
        self%message%method = line(:first - 1)
        self%message%target = line(first + 1:second - 1)
        if (verify(self%message%method, NAME_LETTERS) > 0 .or. scan(self%message%target, BLANKS//achar(0)//CRLF) > 0) then
            call refuse(self, 400)
        else if (.not. is_old .and. line(second + 1:) /= 'HTTP/1.1') then
            call refuse(self, 505)
        end if
    end subroutine read_request_line

    subroutine read_status_line(self, line, is_old)
        type(http_parser_t), intent(inout) :: self
        character(len=*), intent(in) :: line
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
        if (status < 100) then
            call refuse(self, 502)
        else
            self%message%status = int(status)
        end if
    end subroutine read_status_line

    pure subroutine remove_blanks(text, inner)
        !! Around the text.
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: inner
        integer :: first

        first = verify(text, BLANKS)
        inner = ''
        if (first > 0) inner = text(first:verify(text, BLANKS, back=.true.))
    end subroutine remove_blanks

    pure integer(int64) function decimal(text)
        !! -1 for anything but digits, and for more than 18 of them.
        character(len=*), intent(in) :: text
        integer :: i

        decimal = -1
        if (len(text) < 1 .or. len(text) > 18 .or. verify(text, DIGITS) > 0) return
        decimal = 0
        do i = 1, len(text)
            decimal = 10*decimal + index(DIGITS, text(i:i)) - 1
        end do
    end function decimal

    pure integer(int64) function chunk_size(line)
        !! Of a line with a hexadecimal number, before an extension.
        character(len=*), intent(in) :: line
        integer :: i, n, digit

        chunk_size = -1
        n = scan(line, ';'//BLANKS) - 1
        if (n < 0) n = len(line)
        if (n < 1 .or. n > 15) return
        do i = 1, n
            digit = index('0123456789abcdef', to_lower(line(i:i))) - 1
            if (digit < 0) then
                chunk_size = -1
                return
            end if
            chunk_size = 16*max(chunk_size, 0_int64) + digit
        end do
    end function chunk_size

    pure function status_phrase(status) result(phrase)
        integer, intent(in) :: status
        character(len=:), allocatable :: phrase

        select case (status)
        case (100); phrase = 'Continue'
        case (101); phrase = 'Switching Protocols'
        case (200); phrase = 'OK'
        case (201); phrase = 'Created'
        case (204); phrase = 'No Content'
        case (206); phrase = 'Partial Content'
        case (302); phrase = 'Found'
        case (304); phrase = 'Not Modified'
        case (400); phrase = 'Bad Request'
        case (401); phrase = 'Unauthorized'
        case (403); phrase = 'Forbidden'
        case (404); phrase = 'Not Found'
        case (405); phrase = 'Method Not Allowed'
        case (413); phrase = 'Content Too Large'
        case (409); phrase = 'Conflict'
        case (415); phrase = 'Unsupported Media Type'
        case (416); phrase = 'Range Not Satisfiable'
        case (431); phrase = 'Request Header Fields Too Large'
        case (500); phrase = 'Internal Server Error'
        case (501); phrase = 'Not Implemented'
        case (502); phrase = 'Bad Gateway'
        case (503); phrase = 'Service Unavailable'
        case (505); phrase = 'HTTP Version Not Supported'
        case default; phrase = 'Status'
        end select
    end function status_phrase

end module fortweb_message
