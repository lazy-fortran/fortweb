module fortweb_exchange
    !! One request and its answer, as the hub gives it to a program. Texts come
    !! through arguments and never as results of functions, since several
    !! threads work here.
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortweb_head, only: head_find, http_head_t, same_word
    use fortweb_url, only: url_decode
    implicit none
    private

    public :: exchange_begin, exchange_work, form_value

    type, abstract, public :: web_flow_t
        !! A body that is too long for memory, or that is made or used while it
        !! is on its way. The program extends it by what it has to know. It is
        !! asked for one piece after the other, and only as fast as the other
        !! side sends or reads.
    contains
        procedure :: take => flow_take
        procedure :: give => flow_give
        procedure(flow_close), deferred :: close
    end type web_flow_t

    type, public :: exchange_t
        ! the request
        character(len=:), allocatable :: head_text
        type(http_head_t) :: head
        character(len=:), allocatable :: path       ! decoded, begins with "/"
        character(len=:), allocatable :: body       ! whole, unless `flow` takes it
        character(len=:), allocatable :: address    ! of the other side, in numbers
        ! the answer
        integer :: status = 200
        character(len=:), allocatable :: lines      ! header lines, by `set`
        character(len=:), allocatable :: content
        character(len=:), pointer :: shared => null()   ! instead of `content`, stays unchanged as long as the hub
        class(web_flow_t), allocatable :: flow
        logical :: flow_takes = .false.             ! the body of the request
        logical :: flow_gives = .false.             ! the body of the answer
        integer(int64) :: flow_size = -1            ! bytes it will give, if that is known
        character(len=:), allocatable :: channel    ! the answer goes on with what is told there
        logical :: is_text = .false.                ! by its kind, as `reply` knows it
        logical :: is_packable = .true.             ! a text may be compressed on its way
        integer(int64) :: most_body = 1048576       ! bytes, more is refused
        procedure(exchange_work), pointer, nopass :: later => null()    ! finishes the answer in a worker
        logical :: in_worker = .false.              ! `flow` too, since it may have to wait
        logical :: is_bulk = .false.                ! nobody looks at how long it takes, so no delay is counted
        type(c_ptr) :: context = c_null_ptr         ! of the hub
        ! for the hub
        integer(int64) :: guest = 0
        integer :: loop = 0, turn = 0
        logical :: stays = .false.
        character(len=:), allocatable :: piece
        logical :: is_last_piece = .false., has_failed = .false.
        type(exchange_t), pointer :: next => null()
    contains
        procedure :: asks => exchange_asks
        procedure :: header => exchange_header
        procedure :: query => exchange_query
        procedure :: set => exchange_set
        procedure :: reply => exchange_reply
    end type exchange_t

    abstract interface
        subroutine exchange_work(exchange)
            import :: exchange_t
            type(exchange_t), intent(inout) :: exchange
        end subroutine exchange_work

        subroutine flow_close(self)
            !! Always called once, also if the other side has gone.
            import :: web_flow_t
            class(web_flow_t), intent(inout) :: self
        end subroutine flow_close
    end interface

contains

    subroutine flow_take(self, piece, is_last)
        !! The next bytes of the request, at most some hundred KiB, none if the
        !! last piece was not known to be the last.
        class(web_flow_t), intent(inout) :: self
        character(len=*), intent(in) :: piece
        logical, intent(in) :: is_last

        associate (unused => self, unused_too => piece, unused_3 => is_last); end associate
    end subroutine flow_take

    subroutine flow_give(self, piece, is_last, has_failed)
        !! The next bytes of the answer, best some hundred KiB. After
        !! `has_failed` the connection ends, so that the other side notices.
        class(web_flow_t), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: piece
        logical, intent(out) :: is_last, has_failed

        associate (unused => self); end associate
        piece = ''
        is_last = .true.
        has_failed = .false.
    end subroutine flow_give

    subroutine exchange_begin(exchange, text, head)
        !! For the hub. `exchange%status` is 400 for a target that is not a
        !! path.
        type(exchange_t), intent(inout) :: exchange
        character(len=*), intent(in) :: text
        type(http_head_t), intent(in) :: head
        integer :: last

        exchange%head_text = text
        exchange%head = head
        exchange%lines = ''
        associate (target => text(head%target%first:head%target%last))
            last = index(target, '?') - 1
            if (last < 0) last = len(target)
            exchange%path = '/'
            if (target(1:1) == '/') then
                if (index(target(:last), '%') == 0) then
                    exchange%path = target(:last)
                else
                    call url_decode(target(:last), exchange%path)
                end if
            else if (target /= '*') then
                exchange%status = 400
            end if
        end associate
    end subroutine exchange_begin

    pure logical function exchange_asks(self, method)
        !! Whether this is the method. HEAD is like GET for the program.
        class(exchange_t), intent(in) :: self
        character(len=*), intent(in) :: method

        associate (own => self%head_text(self%head%method%first:self%head%method%last))
            exchange_asks = own == method .and. len(own) == len(method)
            if (method == 'GET' .and. own == 'HEAD') exchange_asks = .true.
        end associate
    end function exchange_asks

    pure subroutine exchange_header(self, name, value, found)
        !! The first header line of this name, which is empty if there is none.
        class(exchange_t), intent(in) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: value
        logical, intent(out), optional :: found
        integer :: k

        k = head_find(self%head_text, self%head, name)
        value = ''
        if (k > 0) value = self%head_text(self%head%values(k)%first:self%head%values(k)%last)
        if (present(found)) found = k > 0
    end subroutine exchange_header

    subroutine exchange_query(self, name, value, found)
        !! What stands behind "name=" in the query, decoded.
        class(exchange_t), intent(in) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: value
        logical, intent(out), optional :: found
        integer :: mark

        associate (target => self%head_text(self%head%target%first:self%head%target%last))
            mark = index(target, '?')
            if (mark == 0) mark = len(target)
            call form_value(target(mark + 1:), name, value, found)
        end associate
    end subroutine exchange_query

    subroutine form_value(form, name, value, found)
        !! The same for the body of a form.
        character(len=*), intent(in) :: form, name
        character(len=:), allocatable, intent(out) :: value
        logical, intent(out), optional :: found
        character(len=:), allocatable :: key
        integer :: first, last, equals

        value = ''
        if (present(found)) found = .false.
        first = 1
        do while (first <= len(form))
            last = first + index(form(first:), '&') - 2
            if (last < first - 1) last = len(form)
            equals = first - 1 + index(form(first:last), '=')
            if (equals < first) equals = last + 1
            call url_decode(form(first:equals - 1), key, plus_is_blank=.true.)
            if (key == name .and. len(key) == len(name)) then
                call url_decode(form(equals + 1:last), value, plus_is_blank=.true.)
                if (present(found)) found = .true.
                return
            end if
            first = last + 2
        end do
    end subroutine form_value

    pure subroutine exchange_set(self, name, value)
        !! Adds a header line to the answer. A line feed in the value would
        !! begin another line, so everything from there on is left out.
        class(exchange_t), intent(inout) :: self
        character(len=*), intent(in) :: name, value
        integer :: n

        n = scan(value, achar(13)//achar(10)//achar(0)) - 1
        if (n < 0) n = len(value)
        if (same_word(name, 'content-encoding')) self%is_packable = .false.
        self%lines = self%lines//name//': '//value(:n)//achar(13)//achar(10)
    end subroutine exchange_set

    pure subroutine exchange_reply(self, status, kind, content)
        !! `kind` is the Content-Type.
        class(exchange_t), intent(inout) :: self
        integer, intent(in) :: status
        character(len=*), intent(in) :: kind, content

        self%status = status
        self%is_text = index(kind, 'text/') == 1 .or. index(kind, 'json') > 0 .or. index(kind, 'xml') > 0 .or. &
            index(kind, 'javascript') > 0
        call self%set('Content-Type', kind)
        self%content = content
    end subroutine exchange_reply

end module fortweb_exchange
