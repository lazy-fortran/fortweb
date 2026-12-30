module hub_site
    !! What the hub answers in its tests.
    use, intrinsic :: iso_c_binding, only: c_f_pointer
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_t
    use fortstd_system, only: time_sleep
    use fortweb_cover, only: web_cover_t
    use fortweb_exchange, only: exchange_t, web_flow_t
    use, intrinsic :: iso_c_binding, only: c_ptr
    implicit none
    private

    public :: site_answer, site_early, open_flows, new_mask, mask

    type, extends(web_flow_t) :: counting_t
        !! Sums up what it takes and gives numbered lines.
        integer(int64) :: n = 0, sum = 0
        integer :: line = 0, lines = 0, fails_at = -1
    contains
        procedure :: take => counting_take
        procedure :: give => counting_give
        procedure :: close => counting_close
    end type counting_t

    type, extends(web_cover_t) :: mask_t
        !! No encryption, but a cover like one: a greeting first, then records
        !! with their length, which can arrive in any pieces.
        character(len=:), allocatable :: waiting
        logical :: is_client = .false., has_greeted = .false.
    contains
        procedure :: open => mask_open
        procedure :: seal => mask_seal
        procedure :: finish => mask_finish
    end type mask_t

    type(lock_t), save :: lock
    integer, save :: n_open = 0

contains

    subroutine site_early(exchange)
        type(exchange_t), intent(inout) :: exchange
        type(counting_t) :: flow

        if (exchange%path == '/forbidden') exchange%status = 403
        if (exchange%path /= '/upload' .and. exchange%path /= '/upload-in-worker') return
        call count_open(1)
        exchange%flow = flow
        exchange%flow_takes = .true.
        exchange%in_worker = exchange%path == '/upload-in-worker'
        exchange%most_body = 1000000000
    end subroutine site_early

    subroutine site_answer(exchange)
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: value
        character(len=60) :: text

        select case (exchange%path)
        case ('/')
            call exchange%query('name', value)
            call exchange%reply(200, 'text/plain; charset=utf-8', 'hello '//value)
        case ('/bulk')
            exchange%is_bulk = .true.
            call exchange%reply(200, 'text/plain', 'much')
        case ('/words')
            call exchange%reply(200, 'text/html', repeat('<p>some words that come again</p>'//new_line('a'), 1000))
        case ('/echo')
            call exchange%reply(200, 'application/octet-stream', exchange%body)
        case ('/header')
            call exchange%header('X-Question', value)
            call exchange%set('X-Answer', value)
            exchange%status = 204
        case ('/slow')
            exchange%later => slow
        case ('/long')
            call exchange%reply(200, 'text/plain', repeat('0123456789abcdef', 1000000))
        case ('/lines', '/lines-in-worker', '/broken')
            call give_lines(exchange)
        case ('/upload', '/upload-in-worker')
            select type (flow => exchange%flow)
            type is (counting_t)
                write (text, '(i0, 1x, i0)') flow%n, flow%sum
                call exchange%reply(200, 'text/plain', trim(text))
            end select
        case ('/events')
            exchange%channel = 'news'
            exchange%content = 'data: first'//new_line('a')//new_line('a')
        case ('/address')
            call exchange%reply(200, 'text/plain', exchange%address)
        case default
            call exchange%reply(404, 'text/plain', 'nothing here')
        end select
    end subroutine site_answer

    subroutine slow(exchange)
        type(exchange_t), intent(inout) :: exchange

        call time_sleep(300000000_int64)
        call exchange%reply(200, 'text/plain', 'at last')
    end subroutine slow

    subroutine give_lines(exchange)
        type(exchange_t), intent(inout) :: exchange
        type(counting_t) :: flow
        character(len=:), allocatable :: value

        flow%lines = 100000
        if (exchange%path == '/broken') flow%fails_at = 500
        call exchange%query('size', value)
        if (value == 'known') exchange%flow_size = 7*flow%lines
        call count_open(1)
        exchange%flow = flow
        exchange%flow_gives = .true.
        exchange%in_worker = exchange%path == '/lines-in-worker'
        call exchange%set('Content-Type', 'text/plain')
    end subroutine give_lines

    subroutine counting_take(self, piece, is_last)
        class(counting_t), intent(inout) :: self
        character(len=*), intent(in) :: piece
        logical, intent(in) :: is_last
        integer :: i

        associate (unused => is_last); end associate
        do i = 1, len(piece)
            self%n = self%n + 1
            self%sum = modulo(self%sum + self%n*iachar(piece(i:i)), 1000000007_int64)
        end do
    end subroutine counting_take

    subroutine counting_give(self, piece, is_last, has_failed)
        class(counting_t), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: piece
        logical, intent(out) :: is_last, has_failed
        integer :: i

        allocate (character(len=7*1000) :: piece)
        do i = 1, 1000
            write (piece(7*i - 6:7*i), '(i6, a)') self%line + i, new_line('a')
        end do
        self%line = self%line + 1000
        is_last = self%line == self%lines
        has_failed = self%fails_at >= 0 .and. self%line > self%fails_at
    end subroutine counting_give

    subroutine counting_close(self)
        class(counting_t), intent(inout) :: self

        associate (unused => self); end associate
        call count_open(-1)
    end subroutine counting_close

    subroutine count_open(change)
        integer, intent(in) :: change

        call lock_take(lock)
        n_open = n_open + change
        call lock_give(lock)
    end subroutine count_open

    integer function open_flows()
        call lock_take(lock)
        open_flows = n_open
        call lock_give(lock)
    end function open_flows

    ! the cover

    subroutine new_mask(cover, host, context)
        class(web_cover_t), allocatable, intent(out) :: cover
        character(len=*), intent(in) :: host
        type(c_ptr), intent(in) :: context
        type(mask_t) :: fresh

        associate (unused => context); end associate
        fresh%waiting = ''
        fresh%is_client = len(host) > 0
        cover = fresh
    end subroutine new_mask

    subroutine mask(text, masked)
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: masked
        integer :: i

        masked = text
        do i = 1, len(text)
            masked(i:i) = achar(ieor(iachar(text(i:i)), 165))
        end do
    end subroutine mask

    subroutine mask_open(self, arrived, plain, reply, status)
        class(mask_t), intent(inout) :: self
        character(len=*), intent(in) :: arrived
        character(len=:), allocatable, intent(inout) :: plain, reply
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: part
        integer :: n, code

        self%waiting = self%waiting//arrived
        if (self%is_client .and. .not. self%is_ready) then
            if (.not. self%has_greeted) reply = reply//'HELLO'
            self%has_greeted = .true.
            if (len(self%waiting) < 7) return
            if (self%waiting(:7) /= 'WELCOME') status%code = 1
            self%waiting = self%waiting(8:)
            self%is_ready = .true.
        else if (.not. self%is_ready) then
            if (len(self%waiting) < 5) return
            if (self%waiting(:5) /= 'HELLO') status%code = 1
            self%waiting = self%waiting(6:)
            reply = reply//'WELCOME'
            self%is_ready = .true.
        end if
        do while (len(self%waiting) >= 6)
            read (self%waiting(:6), '(i6)', iostat=code) n
            if (code /= 0) status%code = 1
            if (code /= 0 .or. len(self%waiting) < 6 + n) return
            if (n == 0) self%has_finished = .true.
            call mask(self%waiting(7:6 + n), part)
            plain = plain//part
            self%waiting = self%waiting(7 + n:)
        end do
    end subroutine mask_open

    subroutine mask_seal(self, plain, sealed, status)
        class(mask_t), intent(inout) :: self
        character(len=*), intent(in) :: plain
        character(len=:), allocatable, intent(inout) :: sealed
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: part
        character(len=6) :: size
        integer :: first, last

        if (.not. self%is_ready) status%code = 1
        first = 1
        do while (first <= len(plain))
            last = min(len(plain), first + 9999)
            write (size, '(i6)') last - first + 1
            call mask(plain(first:last), part)
            sealed = sealed//size//part
            first = last + 1
        end do
    end subroutine mask_seal

    subroutine mask_finish(self, sealed)
        class(mask_t), intent(inout) :: self
        character(len=:), allocatable, intent(inout) :: sealed

        associate (unused => self); end associate
        sealed = sealed//'     0'
    end subroutine mask_finish

end module hub_site
