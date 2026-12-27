module fortweb_client
    !! Requests to a server and their answers, over one connection that stays
    !! open for the next request. Nothing is encrypted, so there is no https.
    !! Several threads can each use a client of their own.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, network_close, network_connect, network_connect_local, &
        network_receive, network_send
    use fortstd_status, only: status_t, status_fail, STD_ERR_IO, STD_ERR_UNSUPPORTED
    use fortstd_system, only: time_steady
    use fortweb_message, only: http_message_t, http_parser_t, request_text, PARSER_HAS_MESSAGE, &
        PARSER_NEEDS_MORE
    use fortweb_url, only: url_t, url_host, url_parse
    implicit none
    private

    public :: client_open, client_ask, client_close, web_ask

    integer(int64), parameter :: USUAL_LIMIT = 30000000000_int64    ! nanoseconds

    type, public :: web_client_t
        logical :: is_open = .false.                    ! connected, by the request before
        integer(int64) :: most_body = 1073741824_int64  ! bytes of an answer, more is an error
        character(len=:), allocatable, private :: host
        integer, private :: port = 0
        type(connection_t), private :: connection
        type(http_parser_t), private :: parser
    end type web_client_t

contains

    subroutine web_ask(url, request, answer, status, limit)
        !! One request on a connection of its own. The target comes from the
        !! URL and the method is GET if there is none in `request`. A good
        !! status means that an answer came, whatever `answer%status` says.
        character(len=*), intent(in) :: url
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        type(web_client_t) :: client
        type(http_message_t) :: whole
        type(url_t) :: parts

        call url_parse(url, parts, status)
        if (.not. status%ok()) return
        if (parts%scheme /= 'http') then
            status = status_fail(STD_ERR_UNSUPPORTED, 'ask '//url//': only http is possible')
            return
        end if
        whole = request
        whole%target = parts%target
        whole%is_last = .true.
        call client_open(client, parts%host, parts%port)
        call client_ask(client, whole, answer, status, limit)
        call client_close(client)
    end subroutine web_ask

    subroutine client_open(client, host, port)
        !! Connects with the first request. A host that begins with "/" is the
        !! file at which a program on this computer listens.
        type(web_client_t), intent(out) :: client
        character(len=*), intent(in) :: host
        integer, intent(in) :: port

        client%host = host
        client%port = port
    end subroutine client_open

    subroutine client_ask(client, request, answer, status, limit)
        !! Takes at most `limit` nanoseconds, by default 30 seconds, except for
        !! the search for the name of the server. Connects if necessary. A
        !! server closes a connection that rests, and then the first request
        !! after a rest fails: repeat it if it may arrive twice.
        type(web_client_t), intent(inout) :: client
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        integer(int64) :: deadline

        deadline = time_steady() + USUAL_LIMIT
        if (present(limit)) deadline = time_steady() + limit
        call exchange()
        if (.not. status%ok() .or. answer%is_last .or. request%is_last) call client_close(client)

    contains

        subroutine exchange()
            character(len=:), allocatable :: text, host
            type(http_parser_t) :: fresh
            integer :: state

            if (.not. client%is_open) then
                if (index(client%host, '/') == 1) then
                    call network_connect_local(client%connection, client%host, status, rest())
                else
                    call network_connect(client%connection, client%host, client%port, status, rest())
                end if
                if (.not. status%ok()) return
                client%is_open = .true.
                client%parser = fresh
                client%parser%most_body = client%most_body
                client%parser%answers = .true.
            end if
            host = 'localhost'
            if (index(client%host, '/') /= 1) call url_host(client%host, client%port, host)
            call request_text(request, host, text)
            client%parser%without_body = .false.
            if (allocated(request%method)) client%parser%without_body = request%method == 'HEAD'
            call network_send(client%connection, text, status, rest())
            if (.not. status%ok()) return
            do
                call client%parser%next(answer, state)
                if (state /= PARSER_NEEDS_MORE) exit
                call network_receive(client%connection, text, status, rest())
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

        integer(int64) function rest()
            rest = max(0_int64, deadline - time_steady())
        end function rest
    end subroutine client_ask

    subroutine client_close(client)
        type(web_client_t), intent(inout) :: client
        type(status_t) :: ignored

        if (client%is_open) call network_close(client%connection, ignored)
        client%is_open = .false.
    end subroutine client_close

end module fortweb_client
