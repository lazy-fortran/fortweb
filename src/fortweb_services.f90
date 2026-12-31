module fortweb_services
    !! Services in the local network, such as printers and scanners, that answer
    !! a question to all computers (multicast DNS, RFC 6762, with service
    !! discovery, RFC 6763). The bytes come from strangers: a message that is
    !! not well-formed counts as none.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: datagrams_open, datagrams_receive, datagrams_send, datagrams_t, network_close
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: time_steady
    implicit none
    private

    public :: services_find, services_question

    type, public :: service_t
        character(len=:), allocatable :: name       ! for people, such as "Office printer"
        character(len=:), allocatable :: kind       ! such as _ipp._tcp
        character(len=:), allocatable :: host       ! such as printer.local
        character(len=:), allocatable :: address    ! IPv4, empty if it was not told
        integer :: port = 0
        type(string_list_t) :: values               ! "key=value"
    contains
        procedure :: value => service_value
    end type service_t

    type :: record_t
        character(len=:), allocatable :: name       ! in small letters
        integer :: kind = 0
        character(len=:), allocatable :: target     ! a name, or the address
        integer :: port = 0
        type(string_list_t) :: values
    end type record_t

    type, public :: service_reader_t
        !! Collects messages. What belongs to one service can come in several.
        private
        type(record_t), allocatable :: records(:)
        integer :: n = 0
    contains
        procedure :: add => reader_add
        procedure :: services => reader_services
    end type service_reader_t

    integer, parameter :: IS_ADDRESS = 1, IS_POINTER = 12, IS_TEXT = 16, IS_SERVICE = 33
    integer, parameter :: MOST_RECORDS = 10000
    integer(int64), parameter :: USUAL_LIMIT = 2000000000_int64, PAUSE = 500000000_int64
    integer, parameter :: MDNS_PORT = 5353
    character(len=*), parameter :: DOMAIN = '.local', EVERYONE = '224.0.0.251'

contains

    subroutine services_find(kinds, list, status, limit, host, port)
        !! Asks for services of these kinds, such as "_ipp._tcp", and collects
        !! the answers until the limit, 2 seconds unless given. It asks twice,
        !! since a question can get lost. An empty list is no error. `host`
        !! and `port` ask one computer instead of all.
        character(len=*), intent(in) :: kinds(:)
        type(service_t), allocatable, intent(out) :: list(:)
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        character(len=*), intent(in), optional :: host
        integer, intent(in), optional :: port
        type(datagrams_t) :: datagrams
        type(service_reader_t) :: reader
        type(status_t) :: received, ignored
        character(len=:), allocatable :: question, text, whom, sender
        integer(int64) :: start, now, deadline, until
        integer :: whose_port, number, asked

        allocate (list(0))
        whom = EVERYONE
        if (present(host)) whom = host
        whose_port = MDNS_PORT
        if (present(port)) whose_port = port
        call services_question(kinds, question)
        ! Computers answer a question from this port to everyone, and firewalls
        ! let that through. From any other port they answer to the sender.
        if (.not. present(host)) &
            call datagrams_open(datagrams, status, port=MDNS_PORT, address='0.0.0.0', group=EVERYONE)
        if (present(host) .or. .not. status%ok()) call datagrams_open(datagrams, status, address='0.0.0.0')
        if (.not. status%ok()) return
        start = time_steady()
        deadline = start + USUAL_LIMIT
        if (present(limit)) deadline = start + limit
        asked = 0
        do
            now = time_steady()
            if (now >= deadline) exit
            if (asked < 2 .and. now >= start + asked*PAUSE) then
                call datagrams_send(datagrams, question, whom, whose_port, status)
                if (.not. status%ok()) exit
                asked = asked + 1
            end if
            until = deadline
            if (asked < 2) until = min(deadline, start + asked*PAUSE)
            call datagrams_receive(datagrams, text, sender, number, received, until - now)
            if (received%ok()) then
                call reader%add(text)
            else if (received%code /= STD_ERR_BUSY) then
                status = received
                exit
            end if
        end do
        call network_close(datagrams, ignored)
        call reader%services(kinds, list)
    end subroutine services_find

    subroutine services_question(kinds, text)
        !! One message that asks for all kinds.
        character(len=*), intent(in) :: kinds(:)
        character(len=:), allocatable, intent(out) :: text
        integer :: i

        text = repeat(achar(0), 4)//two(size(kinds))//repeat(achar(0), 6)
        do i = 1, size(kinds)
            text = text//labels(trim(kinds(i))//DOMAIN)//two(IS_POINTER)//two(1)
        end do
    end subroutine services_question

    pure function two(number) result(bytes)
        integer, intent(in) :: number
        character(len=2) :: bytes

        bytes = achar(number/256)//achar(modulo(number, 256))
    end function two

    pure function labels(name) result(text)
        !! Each part of a name after its length, and 0 at the end.
        character(len=*), intent(in) :: name
        character(len=len(name) + 2) :: text
        integer :: i, before

        text = ' '//name//achar(0)
        before = 1
        do i = 2, len(text)
            if (text(i:i) /= '.' .and. i < len(text)) cycle
            text(before:before) = achar(i - before - 1)
            before = i
        end do
        text(len(text):) = achar(0)
    end function labels

    pure integer function value_place(self, key) result(i)
        !! 0 if there is no such key.
        class(service_t), intent(in) :: self
        character(len=*), intent(in) :: key

        do i = 1, self%values%n
            if (index(to_lower(self%values%items(i)%s), to_lower(key)//'=') == 1) return
        end do
        i = 0
    end function value_place

    pure integer function value_length(self, key) result(n)
        class(service_t), intent(in) :: self
        character(len=*), intent(in) :: key
        integer :: i

        n = 0
        i = value_place(self, key)
        if (i > 0) n = len(self%values%items(i)%s) - len(key) - 1
    end function value_length

    function service_value(self, key) result(value)
        !! Empty if there is no such key. The case of its letters does not
        !! matter.
        class(service_t), intent(in) :: self
        character(len=*), intent(in) :: key
        character(len=value_length(self, key)) :: value
        integer :: i

        i = value_place(self, key)
        if (i > 0) value = self%values%items(i)%s(len(key) + 2:)
    end function service_value

    ! reading

    subroutine reader_add(self, text)
        !! The answers of one message. A question of somebody else has none.
        class(service_reader_t), intent(inout) :: self
        character(len=*), intent(in) :: text
        type(record_t) :: record
        character(len=:), allocatable :: name
        integer :: at, before, i, size_of_data
        logical :: is_right

        if (.not. allocated(self%records)) allocate (self%records(16))
        if (len(text) < 12) return
        before = self%n
        at = 13
        is_right = .true.
        do i = 1, number_at(text, 5)
            call read_name(text, at, name, is_right)
            at = at + 4
            if (.not. is_right) return
        end do
        do i = 1, number_at(text, 7) + number_at(text, 9) + number_at(text, 11)
            call read_name(text, at, name, is_right)
            if (is_right) is_right = at + 9 <= len(text)
            if (.not. is_right) exit
            size_of_data = number_at(text, at + 8)
            is_right = at + 9 + size_of_data <= len(text)
            if (.not. is_right) exit
            call to_lower_case(name, record%name)
            record%kind = number_at(text, at)
            at = at + 10
            call read_data(text, at, size_of_data, record, is_right)
            if (.not. is_right) exit
            at = at + size_of_data
            call keep(self, record)
        end do
        if (.not. is_right) self%n = before
    end subroutine reader_add

    subroutine to_lower_case(name, small)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: small

        small = to_lower(name)
    end subroutine to_lower_case

    subroutine read_data(text, first, n, record, is_right)
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, n
        type(record_t), intent(inout) :: record
        logical, intent(out) :: is_right
        character(len=15) :: address
        integer :: at, i

        is_right = .true.
        record%target = ''
        record%port = 0
        record%values%n = 0
        select case (record%kind)
        case (IS_POINTER)
            at = first
            call read_name(text, at, record%target, is_right)
        case (IS_SERVICE)
            is_right = n >= 7
            if (.not. is_right) return
            record%port = number_at(text, first + 4)
            at = first + 6
            call read_name(text, at, record%target, is_right)
        case (IS_ADDRESS)
            is_right = n == 4
            if (.not. is_right) return
            write (address, '(i0,3(".",i0))') (ichar(text(i:i)), i = first, first + 3)
            record%target = trim(address)
        case (IS_TEXT)
            at = first
            do while (at < first + n)
                i = ichar(text(at:at))
                is_right = at + i < first + n
                if (.not. is_right) return
                if (i > 0) call record%values%push(text(at + 1:at + i))
                at = at + i + 1
            end do
        end select
    end subroutine read_data

    subroutine read_name(text, at, name, is_right)
        !! The parts with dots between them. `at` moves behind the name, whose
        !! rest can be a pointer to an earlier place.
        character(len=*), intent(in) :: text
        integer, intent(inout) :: at
        character(len=:), allocatable, intent(out) :: name
        logical, intent(out) :: is_right
        integer :: here, n, jumps

        name = ''
        is_right = .false.
        here = at
        jumps = 0
        do
            if (here > len(text)) return
            n = ichar(text(here:here))
            if (n == 0) then
                if (jumps == 0) at = here + 1
                exit
            else if (n >= 192) then
                if (here + 1 > len(text)) return
                if (jumps == 0) at = here + 2
                jumps = jumps + 1
                if (jumps > 32) return          ! a circle
                here = modulo(number_at(text, here), 16384) + 1
            else
                if (n > 63 .or. here + n > len(text) .or. len(name) > 255) return
                if (len(name) > 0) name = name//'.'
                name = name//text(here + 1:here + n)
                here = here + n + 1
            end if
        end do
        is_right = .true.
    end subroutine read_name

    pure integer function number_at(text, at)
        character(len=*), intent(in) :: text
        integer, intent(in) :: at

        number_at = 256*ichar(text(at:at)) + ichar(text(at + 1:at + 1))
    end function number_at

    subroutine keep(self, record)
        class(service_reader_t), intent(inout) :: self
        type(record_t), intent(in) :: record
        type(record_t), allocatable :: grown(:)

        if (self%n == MOST_RECORDS) return
        if (self%n == size(self%records)) then
            allocate (grown(2*self%n))
            grown(:self%n) = self%records
            call move_alloc(grown, self%records)
        end if
        self%n = self%n + 1
        self%records(self%n) = record
    end subroutine keep

    ! services

    subroutine reader_services(self, kinds, list)
        !! Each one that told its host and port, once.
        class(service_reader_t), intent(in) :: self
        character(len=*), intent(in) :: kinds(:)
        type(service_t), allocatable, intent(out) :: list(:)
        type(service_t) :: service
        integer :: i, k
        logical :: is_whole

        allocate (list(0))
        do i = 1, self%n
            if (self%records(i)%kind /= IS_POINTER) cycle
            do k = 1, size(kinds)
                if (self%records(i)%name /= to_lower(trim(kinds(k)))//DOMAIN) cycle
                call gather(self, trim(kinds(k)), self%records(i)%target, service, is_whole)
                if (is_whole .and. .not. has(list, service)) list = [list, service]
            end do
        end do
    end subroutine reader_services

    subroutine gather(self, kind, full_name, service, is_whole)
        !! What the records say about one service, the latest word counts.
        class(service_reader_t), intent(in) :: self
        character(len=*), intent(in) :: kind, full_name
        type(service_t), intent(out) :: service
        logical, intent(out) :: is_whole
        integer :: i

        is_whole = .false.
        service%kind = kind
        service%name = full_name(:max(0, len(full_name) - len('.'//kind//DOMAIN)))
        service%host = ''
        service%address = ''
        do i = 1, self%n
            if (self%records(i)%name /= to_lower(full_name)) cycle
            if (self%records(i)%kind == IS_SERVICE) then
                service%host = self%records(i)%target
                service%port = self%records(i)%port
                is_whole = .true.
            else if (self%records(i)%kind == IS_TEXT) then
                service%values = self%records(i)%values
            end if
        end do
        do i = 1, self%n
            if (self%records(i)%kind == IS_ADDRESS .and. self%records(i)%name == to_lower(service%host)) &
                service%address = self%records(i)%target
        end do
    end subroutine gather

    pure logical function has(list, service)
        type(service_t), intent(in) :: list(:), service
        integer :: i

        has = .false.
        do i = 1, size(list)
            has = has .or. (list(i)%name == service%name .and. list(i)%kind == service%kind)
        end do
    end function has
end module fortweb_services
