module fortweb_client
    !! Requests to a server and their answers, over one connection that stays
    !! open for the next request, for https through the cover of `fortweb_tls`.
    !! Several threads can each use a client of their own.
    use, intrinsic :: iso_c_binding, only: c_loc, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortcrypt, only: trust_system, trust_t
    use fortstd_network, only: connection_t, network_close, network_connect, network_connect_local, &
        network_receive, network_send
    use fortstd_status, only: status_t, status_fail, STD_ERR_BUSY, STD_ERR_IO, STD_ERR_UNSUPPORTED
    use fortstd_system, only: time_steady
    use fortweb_cover, only: new_cover, web_cover_t
    use fortweb_message, only: http_message_t, http_parser_t, request_text, PARSER_HAS_MESSAGE, &
        PARSER_NEEDS_MORE
    use fortweb_tls, only: tls_cover
    use fortweb_url, only: url_t, url_host, url_parse
    implicit none
    private

    public :: client_open, client_ask, client_close, web_ask

    integer(int64), parameter :: USUAL_LIMIT = 30000000000_int64    ! nanoseconds
    integer, parameter :: PIECE = 65536                 ! bytes that are sent before the time is looked at again

    type, public :: web_client_t
        logical :: is_open = .false.                    ! connected, by the request before
        integer(int64) :: most_body = 1073741824_int64  ! bytes of an answer, more is an error
        integer(int64) :: connect_limit = huge(0_int64) ! nanoseconds to connect, within the limit of the request
        integer(int64) :: idle_limit = huge(0_int64)/2  ! nanoseconds in which 64 KiB are sent or something arrives
        logical, pointer :: is_over => null() ! another thread sets it to end a request that still sends
        character(len=:), allocatable, private :: host
        integer, private :: port = 0
        type(connection_t), private :: connection
        type(http_parser_t), private :: parser
        procedure(new_cover), pointer, nopass, private :: new => null()
        type(c_ptr), private :: context = c_null_ptr
        class(web_cover_t), allocatable, private :: cover
        integer(int64), private :: sending = 0          ! nanoseconds that the present request took
    end type web_client_t

contains

    subroutine web_ask(url, request, answer, status, limit, trust)
        !! One request on a connection of its own. The target comes from the
        !! URL and the method is GET if there is none in `request`. A good
        !! status means that an answer came, whatever `answer%status` says.
        !! For https a server has to prove its name. Without `trust` the
        !! authorities of the system count, which are read for each request.
        character(len=*), intent(in) :: url
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        type(trust_t), intent(in), target, optional :: trust
        type(trust_t), target :: own
        type(web_client_t) :: client
        type(http_message_t) :: whole
        type(url_t) :: parts

        call url_parse(url, parts, status)
        if (.not. status%ok()) return
        whole = request
        whole%target = parts%target
        whole%is_last = .true.
        select case (parts%scheme)
        case ('http')
            call client_open(client, parts%host, parts%port)
        case ('https')
            if (present(trust)) then
                call client_open(client, parts%host, parts%port, tls_cover, c_loc(trust))
            else
                call trust_system(own, status)
                if (.not. status%ok()) return
                call client_open(client, parts%host, parts%port, tls_cover, c_loc(own))
            end if
        case default
            status = status_fail(STD_ERR_UNSUPPORTED, 'ask '//url//': only http and https are possible')
            return
        end select
        call client_ask(client, whole, answer, status, limit)
        call client_close(client)
    end subroutine web_ask

    subroutine client_open(client, host, port, cover, cover_context)
        !! Connects with the first request. A host that begins with "/" is the
        !! file at which a program on this computer listens. For https the
        !! cover is `tls_cover` and its context the C address of a `trust_t`.
        type(web_client_t), intent(out) :: client
        character(len=*), intent(in) :: host
        integer, intent(in) :: port
        procedure(new_cover), optional :: cover
        type(c_ptr), intent(in), optional :: cover_context

        client%host = host
        client%port = port
        if (present(cover)) client%new => cover
        if (present(cover_context)) client%context = cover_context
    end subroutine client_open

    subroutine client_ask(client, request, answer, status, limit)
        !! Takes at most `limit` nanoseconds, by default 30 seconds, except for
        !! the search for the name of the server. Connects if necessary. A
        !! server closes a connection that rests, and then the first request
        !! after a rest fails: repeat it if it may arrive twice. A line on which
        !! nothing moves ends the request after `client%idle_limit`, with the
        !! code STD_ERR_BUSY like the limit, and so does `client%is_over` if it
        !! becomes true before all is sent. The end of a long request may still
        !! be on its way when all is sent, so the answer may begin later, by as
        !! much time as sending took.
        type(web_client_t), intent(inout) :: client
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        integer(int64) :: deadline

        client%sending = 0
        deadline = time_steady() + USUAL_LIMIT
        if (present(limit)) deadline = time_steady() + limit
        call exchange()
        if (.not. status%ok() .or. answer%is_last .or. request%is_last) call client_close(client)

    contains

        subroutine exchange()
            character(len=:), allocatable :: text, host
            integer(int64) :: before
            integer :: state

            if (.not. client%is_open) then
                call connect(client, status, deadline)
                if (.not. status%ok()) return
            end if
            host = 'localhost'
            if (index(client%host, '/') /= 1) &
                call url_host(client%host, client%port, host, merge(443, 80, associated(client%new)))
            call request_text(request, host, text)
            client%parser%without_body = .false.
            if (allocated(request%method)) client%parser%without_body = request%method == 'HEAD'
            before = time_steady()
            call send(client, text, status, deadline)
            if (.not. status%ok()) return
            client%sending = time_steady() - before
            do
                call client%parser%next(answer, state)
                if (state /= PARSER_NEEDS_MORE) exit
                call receive(client, text, status, deadline)
                if (.not. status%ok()) return
                if (len(text) == 0) then
                    call client%parser%finish(answer, state)
                    exit
                end if
                call client%parser%add(text)
            end do
            if (state /= PARSER_HAS_MESSAGE) &
                status = status_fail(STD_ERR_IO, 'no whole answer from '//client%host)
        end subroutine exchange
    end subroutine client_ask

    subroutine client_close(client)
        type(web_client_t), intent(inout) :: client
        type(status_t) :: ignored
        character(len=:), allocatable :: last

        if (client%is_open .and. allocated(client%cover)) then
            last = ''
            call client%cover%finish(last)
            if (len(last) > 0) call network_send(client%connection, last, ignored, 1000000000_int64)
        end if
        if (client%is_open) call network_close(client%connection, ignored)
        client%is_open = .false.
    end subroutine client_close

    ! ------ The connection, with a cover or without

    integer(int64) function rest(deadline)
        integer(int64), intent(in) :: deadline

        rest = max(0_int64, deadline - time_steady())
    end function rest

    subroutine send_pieces(client, text, status, deadline)
        type(web_client_t), intent(in) :: client
        character(len=*), intent(in) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        integer(int64) :: first

        do first = 1, len(text, int64), PIECE
            if (associated(client%is_over)) then
                if (client%is_over) then
                    status = status_fail(STD_ERR_BUSY, 'the request was ended')
                    return
                end if
            end if
            call network_send(client%connection, text(first:min(len(text, int64), first + PIECE - 1)), status, &
                min(client%idle_limit, rest(deadline)))
            if (.not. status%ok()) return
        end do
    end subroutine send_pieces

    subroutine receive_some(client, text, status, deadline)
        type(web_client_t), intent(inout) :: client
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline

        call network_receive(client%connection, text, status, min(client%idle_limit + client%sending, rest(deadline)))
        client%sending = 0
    end subroutine receive_some

    subroutine connect(client, status, deadline)
        type(web_client_t), intent(inout) :: client
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        type(http_parser_t) :: fresh
        character(len=:), allocatable :: early

        if (index(client%host, '/') == 1) then
            call network_connect_local(client%connection, client%host, status, &
                min(client%connect_limit, rest(deadline)))
        else
            call network_connect(client%connection, client%host, client%port, status, &
                min(client%connect_limit, rest(deadline)))
        end if
        if (.not. status%ok()) return
        client%is_open = .true.
        client%parser = fresh
        client%parser%most_body = client%most_body
        client%parser%answers = .true.
        if (.not. associated(client%new)) return
        call client%new(client%cover, client%host, client%context)
        call uncover(client, '', early, status, deadline)
        do while (status%ok() .and. .not. (client%cover%is_ready .or. client%cover%has_finished))
            call receive(client, early, status, deadline)
        end do
        if (len(early) > 0) call client%parser%add(early)
        if (.not. status%ok()) call client_close(client)
    end subroutine connect

    subroutine uncover(client, arrived, plain, status, deadline)
        !! What the cover has to say is sent at once, also after an error.
        type(web_client_t), intent(inout) :: client
        character(len=*), intent(in) :: arrived
        character(len=:), allocatable, intent(out) :: plain
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        type(status_t) :: sent
        character(len=:), allocatable :: reply

        plain = ''
        reply = ''
        call client%cover%open(arrived, plain, reply, status)
        if (len(reply) > 0) call send_pieces(client, reply, sent, deadline)
        if (status%ok()) status = sent
    end subroutine uncover

    subroutine send(client, text, status, deadline)
        type(web_client_t), intent(inout) :: client
        character(len=*), intent(in) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        character(len=:), allocatable :: sealed

        if (.not. allocated(client%cover)) then
            call send_pieces(client, text, status, deadline)
            return
        end if
        sealed = ''
        call client%cover%seal(text, sealed, status)
        if (status%ok()) call send_pieces(client, sealed, status, deadline)
    end subroutine send

    subroutine receive(client, text, status, deadline)
        !! With a cover one call may bring nothing yet, so it returns with an
        !! empty text only at the end that the server has announced.
        type(web_client_t), intent(inout) :: client
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        character(len=:), allocatable :: arrived
        logical :: was_ready

        text = ''
        if (.not. allocated(client%cover)) then
            call receive_some(client, text, status, deadline)
            return
        end if
        was_ready = client%cover%is_ready
        do while (len(text) == 0 .and. .not. client%cover%has_finished)
            call receive_some(client, arrived, status, deadline)
            if (status%ok() .and. len(arrived) == 0) &
                status = status_fail(STD_ERR_IO, client%host//' ended the connection without notice')
            if (status%ok()) call uncover(client, arrived, text, status, deadline)
            if (.not. status%ok() .or. (client%cover%is_ready .neqv. was_ready)) return
        end do
    end subroutine receive

end module fortweb_client
