module load_parts
    !! Asks one address as fast as it answers, over connections that stay
    !! open, and notes how long each answer takes.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, network_close
    use fortstd_ready
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    use fortweb_head, only: head_length, head_parse, http_head_t
    implicit none
    private

    public :: run_client, delay_at

    integer(int64), parameter, public :: SECOND = 1000000000
    integer, parameter :: ROOM = 1048576, CLASSES = 400, PLACES = 1048576

    type :: line_t
        type(connection_t) :: connection
        integer :: number = 0
        logical :: is_connected = .false., is_open = .false.
        integer(int64) :: asked = 0, missing = -1       ! bytes of the answer, -1 before its head
        character(len=:), allocatable :: head
    end type line_t

    type, public :: client_t
        !! One thread.
        character(len=:), allocatable :: address, question
        integer :: port = 80, connections = 1
        integer(int64) :: until = 0
        type(line_t), allocatable :: lines(:)
        type(ready_t) :: ready
        character(len=:), allocatable :: buffer
        integer(int64) :: answers = 0, wrong = 0, broken = 0, bytes = 0, slowest = 0
        integer(int64) :: delays(0:CLASSES - 1) = 0     ! 16 classes for each doubling
    end type client_t

contains

    recursive subroutine run_client(context)
        type(c_ptr), intent(in) :: context
        type(client_t), pointer :: client
        type(ready_event_t) :: events(256)
        type(status_t) :: status
        integer :: k, n, place

        call c_f_pointer(context, client)
        call ready_open(client%ready, status)
        if (.not. status%ok()) error stop 'no set of connections'
        allocate (client%lines(client%connections))
        allocate (character(len=ROOM) :: client%buffer)
        do k = 1, client%connections
            call open_line(client, k)
        end do
        do while (time_steady() < client%until)
            call ready_wait(client%ready, events, n, status, SECOND/10)
            do k = 1, n
                place = int(modulo(events(k)%tag, int(PLACES, int64)))
                associate (line => client%lines(place))
                    if (events(k)%tag /= place + int(line%number, int64)*PLACES) cycle
                    if (.not. line%is_connected) then
                        call connected(client, place)
                    else if (events(k)%can_read .or. events(k)%has_ended) then
                        call read_some(client, place)
                    end if
                end associate
            end do
        end do
        do k = 1, client%connections
            call network_close(client%lines(k)%connection, status)
        end do
        call ready_close(client%ready)
    end subroutine run_client

    subroutine open_line(client, place)
        type(client_t), intent(inout) :: client
        integer, intent(in) :: place
        type(status_t) :: status

        associate (line => client%lines(place))
            line%number = line%number + 1
            line%is_connected = .false.
            line%missing = -1
            line%head = ''
            call network_connect_begin(line%connection, client%address, client%port, status)
            if (status%ok()) call ready_add(client%ready, line%connection, place + int(line%number, int64)*PLACES, &
                status, reads=.false., writes=.true.)
            line%is_open = status%ok()
        end associate
    end subroutine open_line

    subroutine connected(client, place)
        type(client_t), intent(inout) :: client
        integer, intent(in) :: place
        type(status_t) :: status

        associate (line => client%lines(place))
            call network_connect_end(line%connection, status)
            if (.not. status%ok()) then
                call again(client, place)
                return
            end if
            line%is_connected = .true.
            call ready_change(client%ready, line%connection, place + int(line%number, int64)*PLACES, status, &
                reads=.true., writes=.false.)
        end associate
        call ask(client, place)
    end subroutine connected

    subroutine again(client, place)
        !! A connection has broken, and another one takes its place.
        type(client_t), intent(inout) :: client
        integer, intent(in) :: place
        type(status_t) :: ignored

        client%broken = client%broken + 1
        call ready_remove(client%ready, client%lines(place)%connection)
        call network_close(client%lines(place)%connection, ignored)
        call open_line(client, place)
    end subroutine again

    subroutine ask(client, place)
        type(client_t), intent(inout) :: client
        integer, intent(in) :: place
        type(status_t) :: status
        integer(int64) :: sent

        associate (line => client%lines(place))
            line%asked = time_steady()
            line%missing = -1
            line%head = ''
            call network_send_now(line%connection, client%question, sent, status)
            if (.not. status%ok() .or. sent < len(client%question)) call again(client, place)
        end associate
    end subroutine ask

    subroutine read_some(client, place)
        type(client_t), intent(inout) :: client
        integer, intent(in) :: place
        type(status_t) :: status
        type(http_head_t) :: head
        integer(int64) :: got
        integer :: n
        logical :: finished

        associate (line => client%lines(place))
            call network_receive_now(line%connection, client%buffer, got, finished, status)
            if (finished .or. .not. status%ok()) then
                call again(client, place)
                return
            end if
            client%bytes = client%bytes + got
            if (line%missing < 0) then
                line%head = line%head//client%buffer(:got)
                n = head_length(line%head, 0)
                if (n == 0) return
                call head_parse(line%head(:n), .true., head)
                if (head%status /= 200) client%wrong = client%wrong + 1
                line%missing = head%size - (len(line%head) - n)
            else
                line%missing = line%missing - got
            end if
            if (line%missing > 0) return
            call note(client, time_steady() - line%asked)
        end associate
        call ask(client, place)
    end subroutine read_some

    subroutine note(client, time)
        type(client_t), intent(inout) :: client
        integer(int64), intent(in) :: time
        integer :: class

        client%answers = client%answers + 1
        client%slowest = max(client%slowest, time)
        class = int(16*log(max(1d3, real(time, kind(1d0)))/1d3)/log(2d0))
        client%delays(min(class, CLASSES - 1)) = client%delays(min(class, CLASSES - 1)) + 1
    end subroutine note

    real function delay_at(delays, share) result(micro)
        !! Within how many microseconds this share of the answers came.
        integer(int64), intent(in) :: delays(0:)
        real, intent(in) :: share
        integer(int64) :: n
        integer :: class

        n = 0
        do class = 0, size(delays) - 1
            n = n + delays(class)
            if (n >= share*real(sum(delays), kind(1d0))) exit
        end do
        micro = 2.0**((class + 1)/16.0)
    end function delay_at

end module load_parts

program load
    !!     load ADDRESS PORT PATH CONNECTIONS THREADS SECONDS [HEADER LINE]
    use, intrinsic :: iso_c_binding, only: c_loc
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: background_start, background_t, background_wait
    use fortstd_ready, only: network_allow
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    use load_parts
    implicit none
    character(len=2), parameter :: NL = achar(13)//achar(10)
    character(len=1000) :: words(7)
    type(client_t), allocatable, target :: clients(:)
    type(background_t), allocatable :: threads(:)
    type(status_t) :: status
    integer(int64), allocatable :: delays(:)
    integer(int64) :: until
    integer :: port, connections, n, seconds, k

    words = ''
    do k = 1, command_argument_count()
        call get_command_argument(k, words(k))
    end do
    if (command_argument_count() < 6) error stop 'load ADDRESS PORT PATH CONNECTIONS THREADS SECONDS [HEADER LINE]'
    read (words(2), *) port
    read (words(4), *) connections
    read (words(5), *) n
    read (words(6), *) seconds
    if (words(7) /= '') words(7) = trim(words(7))//NL
    call network_allow(connections + 100_int64, status)
    allocate (clients(n), threads(n))
    until = time_steady() + seconds*SECOND
    do k = 1, n
        clients(k)%address = trim(words(1))
        clients(k)%port = port
        clients(k)%question = 'GET '//trim(words(3))//' HTTP/1.1'//NL//'Host: localhost'//NL//trim(words(7))//NL
        clients(k)%connections = connections/n + merge(1, 0, k <= modulo(connections, n))
        clients(k)%until = until
        call background_start(threads(k), run_client, c_loc(clients(k)), status)
        if (.not. status%ok()) error stop 'no thread'
    end do
    do k = 1, n
        call background_wait(threads(k))
    end do
    delays = clients(1)%delays
    do k = 2, n
        delays = delays + clients(k)%delays
    end do
    print '(i0, a, i0, a, i0, a, f0.1, a)', sum(clients%answers)/seconds, ' answers/s, ', sum(clients%wrong), ' not 200, ', &
        sum(clients%broken), ' broken connections, ', sum(clients%bytes)/1e6/seconds, ' MB/s'
    print '(4(a, f0.0), a)', 'microseconds: half within ', delay_at(delays, 0.5), ', 99 % ', delay_at(delays, 0.99), &
        ', 99.9 % ', delay_at(delays, 0.999), ', slowest ', maxval(clients%slowest)/1e3, ''
end program load
