module fortweb_fetch_state
    !! What a fetcher keeps: tasks, each a request with the answer as far as it
    !! has come, and lines, the connections that they use one after the other.
    use, intrinsic :: iso_c_binding, only: c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_lookup, only: lookup_t
    use fortstd_network, only: connection_t
    use fortstd_parallel, only: lock_t
    use fortstd_ready, only: ready_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortweb_body, only: body_t
    use fortweb_cover, only: new_cover, web_cover_t
    use fortweb_exchange, only: web_flow_t
    use fortweb_head, only: head_find, http_head_t
    implicit none
    private

    integer(int64), parameter, public :: SECOND = 1000000000_int64, LONGEST = 2_int64**62
    integer, parameter, public :: PLACES = 1048576          ! a tag is a place and PLACES times a number
    integer, parameter, public :: BUFFER_ROOM = 262144

    ! what a line does
    integer, parameter, public :: FREE = 0, LOOKS_UP = 1, CONNECTS = 2, GREETS = 3, SENDS = 4, READS_HEAD = 5, &
        READS_BODY = 6, RESTS = 7

    type, public :: fetch_limits_t
        !! Times in nanoseconds, sizes in bytes.
        integer(int64) :: whole = 120*SECOND                ! from the start to the end of the answer
        integer(int64) :: connect = 10*SECOND               ! for each address of a name
        integer(int64) :: idle = 20*SECOND                  ! without any byte
        integer(int64) :: rest = 30*SECOND                  ! a connection that nobody uses
        integer :: resting = 1000                           ! connections that nobody uses
        integer :: head_size = 65536
        integer(int64) :: body_size = 1073741824            ! unless the request has its own limit
    end type fetch_limits_t

    type, public :: fetch_request_t
        character(len=:), allocatable :: url
        character(len=:), allocatable :: method             ! GET without it
        character(len=:), allocatable :: lines              ! header lines, by `set`
        character(len=:), allocatable :: body
        character(len=:), allocatable :: address            ! in numbers, if it is known from before
        integer(int64) :: most_body = -1                    ! of the answer, which is cut there
        class(web_flow_t), allocatable :: flow              ! takes the body of the answer in pieces
        integer(int64) :: tag = 0                           ! comes with the answer
    contains
        procedure :: set => request_set
    end type fetch_request_t

    type, public :: fetch_answer_t
        integer(int64) :: tag = 0
        type(status_t) :: status                            ! good if an answer came, whatever it says
        integer :: code = 0                                 ! 200, for example
        character(len=:), allocatable :: head_text          ! as it came
        type(http_head_t) :: head
        character(len=:), allocatable :: body               ! still compressed, if it came so
        logical :: is_whole = .false.                       ! nothing of the body is missing
        character(len=:), allocatable :: address            ! that the answer came from
        class(web_flow_t), allocatable :: flow              ! of the request
        ! nanoseconds since the start, 0 for what did not happen
        integer(int64) :: time_connected = 0, time_answered = 0, time_ended = 0
    contains
        procedure :: header => answer_header
    end type fetch_answer_t

    type, public :: task_t
        type(fetch_answer_t) :: answer
        character(len=:), allocatable :: scheme, host, text ! `text` is what is sent
        integer :: port = 0
        integer(int64) :: sent = 0, n_body = 0, most_body = 0
        integer(int64) :: started = 0, deadline = 0
        logical :: is_head = .false., may_repeat = .false.
        type(string_list_t) :: addresses
        integer :: n_tried = 0
        type(task_t), pointer :: next => null()
    end type task_t

    type, public :: line_t
        integer(int64) :: tag = 0
        integer :: step = FREE
        integer(int64) :: deadline = LONGEST
        logical :: reads = .false., writes = .false.        ! as the system knows it
        logical :: is_used = .false.                        ! had an answer before, so it may have been closed
        type(connection_t) :: connection
        character(len=:), allocatable :: address, goal
        class(web_cover_t), allocatable :: cover
        character(len=:), allocatable :: sealed, rest       ! to be sent, and what has arrived
        integer(int64) :: n_sealed = 0, first = 1
        integer :: searched = 0
        type(body_t) :: body
        type(task_t), pointer :: task => null()
    end type line_t

    abstract interface
        logical function may_connect(address, context)
            !! Asked before each connection, for the address in numbers.
            import :: c_ptr
            character(len=*), intent(in) :: address
            type(c_ptr), intent(in) :: context
        end function may_connect
    end interface

    type, public :: fetch_state_t
        type(ready_t) :: ready
        type(lookup_t) :: lookup
        type(fetch_limits_t) :: limits
        type(line_t), allocatable :: lines(:)
        integer(int64), allocatable :: goals(:)             ! hash of scheme, host and port of a resting line, else 0
        integer, allocatable :: free(:)
        integer :: n = 0, n_free = 0, n_resting = 0, n_running = 0, hand = 0
        integer(int64) :: last_number = 0, now = 0, look_at = 0
        type(lock_t) :: lock
        logical :: is_woken = .false.                       ! by `fetch_wake`, needs the lock
        character(len=:), allocatable :: buffer
        type(task_t), pointer :: first_done => null(), last_done => null()
        procedure(may_connect), pointer, nopass :: allows => null()
        procedure(new_cover), pointer, nopass :: cover => null()
        type(c_ptr) :: context = c_null_ptr, cover_context = c_null_ptr
    end type fetch_state_t

    public :: may_connect

contains

    pure subroutine request_set(self, name, value)
        !! Adds a header line. A line feed in the value would begin another
        !! line, so everything from there on is left out.
        class(fetch_request_t), intent(inout) :: self
        character(len=*), intent(in) :: name, value
        integer :: n

        n = scan(value, achar(13)//achar(10)//achar(0)) - 1
        if (n < 0) n = len(value)
        if (.not. allocated(self%lines)) self%lines = ''
        self%lines = self%lines//name//': '//value(:n)//achar(13)//achar(10)
    end subroutine request_set

    pure subroutine answer_header(self, name, value, found)
        !! The first header line of this name, empty if there is none.
        class(fetch_answer_t), intent(in) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: value
        logical, intent(out), optional :: found
        integer :: k

        k = 0
        if (allocated(self%head_text)) k = head_find(self%head_text, self%head, name)
        value = ''
        if (k > 0) value = self%head_text(self%head%values(k)%first:self%head%values(k)%last)
        if (present(found)) found = k > 0
    end subroutine answer_header

end module fortweb_fetch_state
