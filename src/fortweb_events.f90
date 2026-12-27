module fortweb_events
    !! Server-sent events, the text of a stream that a browser follows with
    !! `EventSource`: writing one, and reading them from pieces of any size.
    implicit none
    private

    public :: event_text

    type, public :: event_reader_t
        !! Of one stream. A new connection needs a new reader.
        character(len=:), allocatable, private :: buffer
        character(len=:), allocatable, private :: name, data
        integer, private :: first = 1
        logical, private :: has_data = .false., after_return = .false.
    contains
        procedure :: add => reader_add
        procedure :: next => reader_next
    end type event_reader_t

    character(len=1), parameter :: LF = achar(10), CR = achar(13)

contains

    subroutine event_text(data, text, name, id)
        !! `name` is what the reader listens for, `message` if there is none.
        !! `id` is what a browser tells after it has connected again.
        character(len=*), intent(in) :: data
        character(len=:), allocatable, intent(out) :: text
        character(len=*), intent(in), optional :: name, id
        integer :: first, n

        text = ''
        if (present(id)) text = 'id: '//id//LF
        if (present(name)) text = text//'event: '//name//LF
        first = 1
        do
            n = index(data(first:), LF) - 1
            if (n < 0) exit
            text = text//'data: '//data(first:first + n - 1)//LF
            first = first + n + 1
        end do
        text = text//'data: '//data(first:)//LF//LF
    end subroutine event_text

    subroutine reader_add(self, text)
        class(event_reader_t), intent(inout) :: self
        character(len=*), intent(in) :: text

        if (.not. allocated(self%buffer)) then
            self%buffer = text
        else
            self%buffer = self%buffer(self%first:)//text
        end if
        self%first = 1
    end subroutine reader_add

    subroutine reader_next(self, data, found, name)
        !! The next complete event. Comments and events without data are left out.
        class(event_reader_t), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: data
        logical, intent(out) :: found
        character(len=:), allocatable, intent(out), optional :: name
        integer :: n, colon, from

        found = .false.
        data = ''
        if (present(name)) name = 'message'
        if (.not. allocated(self%buffer)) return
        do
            if (self%after_return .and. self%first <= len(self%buffer)) then
                ! the second half of a line end
                if (self%buffer(self%first:self%first) == LF) self%first = self%first + 1
                self%after_return = .false.
            end if
            n = scan(self%buffer(self%first:), CR//LF) - 1
            if (n < 0) return
            self%after_return = self%buffer(self%first + n:self%first + n) == CR
            associate (line => self%buffer(self%first:self%first + n - 1))
                if (n == 0) then
                    if (self%has_data) then
                        call move_alloc(self%data, data)
                        found = .true.
                        if (present(name) .and. allocated(self%name)) call move_alloc(self%name, name)
                    end if
                    if (allocated(self%name)) deallocate (self%name)
                    self%has_data = .false.
                else
                    colon = index(line, ':')
                    if (colon == 0) colon = n + 1
                    from = colon + 1
                    if (from <= n) then
                        if (line(from:from) == ' ') from = from + 1
                    end if
                    select case (line(:colon - 1))
                    case ('data')
                        if (self%has_data) then
                            self%data = self%data//LF//line(from:)
                        else
                            self%data = line(from:)
                        end if
                        self%has_data = .true.
                    case ('event')
                        self%name = line(from:)
                    end select
                end if
            end associate
            self%first = self%first + n + 1
            if (found) return
        end do
    end subroutine reader_next

end module fortweb_events
