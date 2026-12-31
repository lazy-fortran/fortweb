module fortweb_message
    !! HTTP/1.1 messages as texts, for clients and servers, without any call to
    !! the system. The bytes of a connection go into a parser as they arrive,
    !! in pieces of any size, and whole messages come out.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_string, only: str, string_list_t, to_lower
    use fortweb_body, only: body_begin, body_next, body_t, BODY_DONE, BODY_NEEDS_MORE, BODY_PIECE, BODY_WRONG
    use fortweb_head, only: has_body, head_length, head_parse, http_head_t, CRLF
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
        type(body_t), private :: body
        integer(int64), private :: n_body = 0
        integer, private :: searched = 0
        type(http_message_t), private :: message
    contains
        procedure :: add => parser_add
        procedure :: next => parser_next
        procedure :: finish => parser_finish
        procedure :: take => parser_take
        procedure :: waiting => parser_waiting
    end type http_parser_t

    integer, parameter :: AT_HEAD = 0, AT_BODY = 1, REFUSED = 2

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
        text = 'HTTP/1.1 '//str(message%status)//' '//trim(status_phrase(message%status))//CRLF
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

    pure integer function line_length(self, name) result(n)
        !! Of the value. It is declared so, since gfortran keeps the length of a
        !! result with `len=:` in a static variable, which all threads share.
        class(http_message_t), intent(in) :: self
        character(len=*), intent(in) :: name
        integer :: i

        n = 0
        do i = 1, self%names%n
            if (self%names%items(i)%s /= name) cycle
            n = len(self%values%items(i)%s)
            return
        end do
    end function line_length

    function message_header(self, name) result(value)
        !! Empty if there is no such line. The name is written in small letters.
        class(http_message_t), intent(in) :: self
        character(len=*), intent(in) :: name
        character(len=line_length(self, name)) :: value
        integer :: i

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
        integer(int64) :: used, n

        n = len(text, int64)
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
        self%buffer(self%last + 1:self%last + n) = text
        self%last = self%last + n
    end subroutine parser_add

    subroutine parser_next(self, message, state)
        !! The next whole message. Call it until it needs more, since several
        !! can arrive at once.
        class(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(out) :: message
        integer, intent(out) :: state

        call advance(self, message, state, .false.)
    end subroutine parser_next

    subroutine advance(self, message, state, is_closed)
        class(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(inout) :: message
        integer, intent(out) :: state
        logical, intent(in) :: is_closed
        type(http_message_t) :: empty

        do
            state = PARSER_REFUSES
            if (self%step == REFUSED) return
            state = PARSER_NEEDS_MORE
            if (self%step == AT_HEAD) call take_head(self)
            if (self%step == REFUSED) cycle
            if (self%step == AT_HEAD) return
            call take_body(self, is_closed, state)
            if (state /= PARSER_HAS_MESSAGE) return
            if (.not. self%answers .or. self%message%status/100 /= 1 .or. self%message%status == 101) exit
            ! "go on" and hints come before the answer
            self%message = empty
            self%step = AT_HEAD
        end do
        call give(self, message)
    end subroutine advance

    subroutine take_head(self)
        type(http_parser_t), intent(inout) :: self
        type(http_head_t) :: head
        integer :: n, k

        if (.not. allocated(self%buffer)) return
        do while (self%last - self%first >= 1 .and. self%searched == 0)
            ! some clients send an empty line after a body
            if (self%buffer(self%first:self%first + 1) /= CRLF) exit
            self%first = self%first + 2
        end do
        n = head_length(self%buffer(self%first:min(self%last, self%first + self%most_head - 1)), self%searched)
        if (n == 0) then
            self%searched = int(min(self%last - self%first + 1, int(self%most_head, int64)))
            if (self%last - self%first + 1 >= self%most_head) call refuse(self, 431)
            return
        end if
        self%searched = 0
        associate (text => self%buffer(self%first:self%first + n - 1))
            call head_parse(text, self%answers, head)
            self%message%body = ''
            self%step = AT_BODY
            if (head%refusal /= 0) call refuse(self, head%refusal)
            if (self%step /= REFUSED .and. .not. self%answers) then
                self%message%method = text(head%method%first:head%method%last)
                self%message%target = text(head%target%first:head%target%last)
            end if
            do k = 1, head%n
                call self%message%names%push(to_lower(text(head%names(k)%first:head%names(k)%last)))
                call self%message%values%push(text(head%values(k)%first:head%values(k)%last))
            end do
        end associate
        self%message%status = head%status
        self%message%is_last = .not. head%stays
        self%wants_continue = head%wants_continue
        self%first = self%first + n
        if (self%step == REFUSED) return
        call begin_body(self, head)
    end subroutine take_head

    subroutine begin_body(self, head)
        type(http_parser_t), intent(inout) :: self
        type(http_head_t), intent(in) :: head

        call body_begin(self%body, head, self%answers, self%without_body)
        if (self%body%rest > self%most_body) then
            call refuse(self, 413)
        else if (self%answers .and. .not. head%has_size .and. .not. head%is_chunked .and. &
            .not. self%without_body .and. has_body(head%status)) then
            self%message%is_last = .true.       ! it ends with the connection
        else if (self%body%rest > 0) then
            call make_room(self%message%body, 0_int64, self%body%rest)
        end if
    end subroutine begin_body

    subroutine take_body(self, is_closed, state)
        type(http_parser_t), intent(inout) :: self
        logical, intent(in) :: is_closed
        integer, intent(out) :: state
        integer(int64) :: from, to, n
        integer :: part

        do
            call body_next(self%body, self%buffer, self%first, self%last, part, from, to, is_closed)
            if (part == BODY_WRONG) call refuse(self, 400)
            n = to - from + 1
            if (part == BODY_PIECE .and. self%n_body + n > self%most_body) call refuse(self, 413)
            if (self%body%rest > self%most_body - self%n_body - n) call refuse(self, 413)
            state = PARSER_REFUSES
            if (self%step == REFUSED) return
            state = PARSER_NEEDS_MORE
            if (part == BODY_NEEDS_MORE) return
            if (part == BODY_DONE) exit
            call make_room(self%message%body, self%n_body, self%n_body + n)
            self%message%body(self%n_body + 1:self%n_body + n) = self%buffer(from:to)
            self%n_body = self%n_body + n
        end do
        state = PARSER_HAS_MESSAGE
        if (self%n_body < len(self%message%body, int64)) self%message%body = self%message%body(:self%n_body)
    end subroutine take_body

    subroutine parser_finish(self, message, state)
        !! The other side has closed the connection. An answer without a size
        !! ends here. PARSER_NEEDS_MORE means that nothing was cut.
        class(http_parser_t), intent(inout) :: self
        type(http_message_t), intent(out) :: message
        integer, intent(out) :: state

        call advance(self, message, state, .true.)
        if (state /= PARSER_NEEDS_MORE .or. self%first > self%last) return
        call refuse(self, 400)
        state = PARSER_REFUSES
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

    subroutine make_room(body, used, needed)
        character(len=:), allocatable, intent(inout) :: body
        integer(int64), intent(in) :: used, needed
        character(len=:), allocatable :: grown

        if (needed <= len(body, int64)) return
        allocate (character(len=max(needed, 2*used)) :: grown)
        grown(:used) = body(:used)
        call move_alloc(grown, body)
    end subroutine make_room

    pure function status_phrase(status) result(phrase)
        !! With blanks behind it, so that threads can call it.
        integer, intent(in) :: status
        character(len=31) :: phrase

        select case (status)
        case (100); phrase = 'Continue'
        case (101); phrase = 'Switching Protocols'
        case (200); phrase = 'OK'
        case (201); phrase = 'Created'
        case (204); phrase = 'No Content'
        case (206); phrase = 'Partial Content'
        case (302); phrase = 'Found'
        case (303); phrase = 'See Other'
        case (304); phrase = 'Not Modified'
        case (400); phrase = 'Bad Request'
        case (401); phrase = 'Unauthorized'
        case (403); phrase = 'Forbidden'
        case (404); phrase = 'Not Found'
        case (405); phrase = 'Method Not Allowed'
        case (408); phrase = 'Request Timeout'
        case (413); phrase = 'Content Too Large'
        case (409); phrase = 'Conflict'
        case (415); phrase = 'Unsupported Media Type'
        case (416); phrase = 'Range Not Satisfiable'
        case (422); phrase = 'Unprocessable Content'
        case (429); phrase = 'Too Many Requests'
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
