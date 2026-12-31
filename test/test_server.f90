program test_server
    !! A server in a program of its own, asked by the client and by hand-made
    !! requests that arrive in pieces, together, broken or never whole.
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: iso_c_binding, only: c_loc, c_ptr, c_f_pointer
    use fortstd_network, only: connection_t, listener_t, network_accept, network_close, network_connect, network_finish, &
        network_listen, network_receive, network_send
    use fortstd_parallel, only: background_t, background_start, background_wait
    use fortstd_program, only: job_t, program_arguments, program_close, program_start, program_t
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_UNSUPPORTED
    use fortstd_string, only: str, string_list_t
    use fortstd_system, only: file_read_all, file_write_all, folder_create, folder_create_temporary, &
        folder_remove_tree, program_own, time_sleep, time_steady
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, test_assert
    use fortweb_client
    use fortweb_events, only: event_reader_t
    use fortweb_files, only: file_answer
    use fortweb_message, only: http_message_t, http_parser_t
    use fortweb_server
    use fortweb_url, only: target_path
    implicit none

    character(len=2), parameter :: NL = achar(13)//achar(10)
    integer(int64), parameter :: MILLISECOND = 1000000_int64, SECOND = 1000*MILLISECOND
    type(test_suite_t) :: suite
    type(program_t) :: run
    type(string_list_t) :: arguments
    type(status_t) :: status
    character(len=:), allocatable :: root, base
    integer :: port
    logical, target :: is_over = .false.

    call program_arguments(arguments)
    if (arguments%n > 0) then
        call serve(arguments%items(1)%s)
        stop
    end if
    call test_suite_init(suite, 'fortweb_server')
    call begin()
    call files()
    call one_connection()
    call by_hand()
    call many()
    call events()
    call failures()
    call ended_request()
    call idle_lines()
    call program_close(run, status)
    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    ! the server

    subroutine serve(folder)
        character(len=*), intent(in) :: folder
        type(web_server_t) :: server
        type(web_event_t) :: event
        type(http_message_t) :: answer, empty
        type(status_t) :: status
        integer :: late

        call web_open(server, status)
        if (.not. status%ok()) error stop 'cannot listen'
        server%patience = SECOND
        server%most_guests = 300
        call web_watch(server, folder//'/news', 7, status)
        if (.not. status%ok()) error stop 'cannot watch'
        call file_write_all(folder//'/port', str(server%port), status)
        late = 0
        do
            call web_wait(server, event, status)
            if (.not. status%ok()) error stop 'cannot wait'
            if (event%kind == WEB_CHANGED) then
                if (event%tag == 7) call web_tell(server, event%name, name='change')
                cycle
            end if
            answer = empty
            answer%status = 200
            select case (target_path(event%request%target))
            case ('/echo')
                answer%body = event%request%method//' '//event%request%body
            case ('/big')
                answer%body = repeat('0123456789abcdef', 500000)
            case ('/late')
                ! answered with the next request of another guest
                late = event%guest
                cycle
            case ('/now')
                answer%body = 'at last'
                call web_answer(server, late, answer)
                answer = empty
                answer%status = 204
            case ('/events')
                call web_stream(server, event%guest)
                call web_tell(server, 'welcome', guest=event%guest)
                cycle
            case default
                call file_answer(event%request, folder//'/site', answer)
            end select
            call web_answer(server, event%guest, answer)
        end do
    end subroutine serve

    ! the tests

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine begin()
        type(job_t) :: job
        character(len=:), allocatable :: text
        integer(int64) :: deadline
        integer :: ios
        call folder_create_temporary('fortweb-', root, status)
        call folder_create(root//'/site', status)
        call folder_create(root//'/news', status)
        call file_write_all(root//'/site/index.html', '<p>ink</p>', status)
        call program_own(job%program, status)
        call job%arguments%push(root)
        call program_start(run, job, status)
        call check(status%ok(), 'server started')
        deadline = time_steady() + 20*SECOND
        port = 0
        do while (time_steady() < deadline)
            call file_read_all(root//'/port', text, status)
            if (status%ok()) exit
            call time_sleep(10*MILLISECOND)
        end do
        read (text, *, iostat=ios) port
        call check(ios == 0 .and. port > 0, 'server has a port')
        base = 'http://127.0.0.1:'//str(port)
    end subroutine begin

    subroutine ask(method, target, answer, header, value)
        character(len=*), intent(in) :: method, target
        type(http_message_t), intent(out) :: answer
        character(len=*), intent(in), optional :: header, value
        type(http_message_t) :: request
        request%method = method
        if (present(header)) call request%set(header, value)
        call web_ask(base//target, request, answer, status, 10*SECOND)
        call check(status%ok(), method//' '//target//' has an answer')
        if (.not. allocated(answer%body)) answer%body = ''
    end subroutine ask

    subroutine files()
        type(http_message_t) :: answer
        character(len=:), allocatable :: tag
        call ask('GET', '/', answer)
        call check(answer%status == 200 .and. answer%body == '<p>ink</p>', 'a file')
        call check(answer%header('content-type') == 'text/html; charset=utf-8', 'its type')
        call check(answer%header('cache-control') == 'no-cache' .and. &
            answer%header('x-content-type-options') == 'nosniff', 'its rules for a browser')
        tag = answer%header('etag')
        call ask('GET', '/index.html', answer, 'If-None-Match', tag)
        call check(answer%status == 304 .and. len(tag) == 66, 'a file that did not change')
        call ask('GET', '/index.html', answer, 'If-None-Match', '"x"')
        call check(answer%status == 200, 'a file that changed')
        call ask('HEAD', '/', answer)
        call check(answer%status == 200 .and. len(answer%body) == 0 .and. &
            answer%header('content-length') == '10', 'only the head of a file')
        call ask('POST', '/', answer)
        call check(answer%status == 405 .and. answer%header('allow') == 'GET, HEAD', 'a file takes nothing')
        call ask('GET', '/%2e%2e/port', answer)
        call check(answer%status == 404, 'nothing outside the folder')
        call ask('GET', '/none', answer)
        call check(answer%status == 404, 'no such file')
    end subroutine files

    subroutine one_connection()
        type(web_client_t) :: client
        type(http_message_t) :: request, answer
        integer :: i
        logical :: stays
        call client_open(client, 'localhost', port)
        request%method = 'POST'
        request%target = '/echo'
        stays = .true.
        do i = 1, 100
            request%body = repeat('x', i*1000)
            call client_ask(client, request, answer, status, 10*SECOND)
            if (.not. status%ok()) exit
            stays = stays .and. client%is_open .and. answer%body == 'POST '//request%body
        end do
        call check(status%ok() .and. stays, 'a hundred requests on one connection')
        request%body = repeat('x', 1048577)
        call client_ask(client, request, answer, status, 10*SECOND)
        ! the server may close while the client still sends
        if (status%ok()) call check(answer%status == 413 .and. .not. client%is_open, 'too long a body')
        request%method = 'GET'
        request%target = '/big'
        request%body = ''
        call client_ask(client, request, answer, status, 20*SECOND)
        call check(status%ok(), 'the client connects again')
        call check(answer%body == repeat('0123456789abcdef', 500000), 'a long answer')
        call client_close(client)
    end subroutine one_connection

    subroutine talk(text, reply, pieces, finish)
        !! Everything until the server closes, or half a second passes.
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: reply
        integer, intent(in), optional :: pieces
        logical, intent(in), optional :: finish
        type(connection_t) :: connection
        character(len=:), allocatable :: part
        character(len=9000000), save :: all         ! joined texts of this size may not fit on the stack
        integer :: i, n, step
        step = max(1, len(text))
        if (present(pieces)) step = pieces
        n = 0
        call network_connect(connection, '127.0.0.1', port, status, 10*SECOND)
        do i = 1, len(text), step
            call network_send(connection, text(i:min(len(text), i + step - 1)), status)
            if (step < len(text)) call time_sleep(MILLISECOND)
        end do
        if (present(finish)) call network_finish(connection, status)
        do
            call network_receive(connection, part, status, SECOND/2)
            if (.not. status%ok() .or. len(part) == 0) exit
            all(n + 1:n + len(part)) = part
            n = n + len(part)
        end do
        reply = all(:n)
        call network_close(connection, status)
    end subroutine talk

    subroutine by_hand()
        character(len=:), allocatable :: reply
        character(len=*), parameter :: ECHO = 'POST /echo HTTP/1.1'//NL//'Content-Length: 2'//NL//NL
        call talk(ECHO//'ab'//ECHO//'cd'//'GET /echo HTTP/1.0'//NL//NL, reply)
        call check(in_order(reply, 'POST ab', 'POST cd', 'GET '), 'three requests at once, answered in order')
        call talk(ECHO//'ab', reply, pieces=1)
        call check(index(reply, 'POST ab') > 0, 'a request in single bytes')
        call talk(ECHO//'ab', reply, finish=.true.)
        call check(index(reply, 'POST ab') > 0, 'an answer to a guest that sends no more')
        call talk('GET /big HTTP/1.1'//NL//NL, reply, finish=.true.)
        call check(len(reply) > 8000000, 'also a long one')
        call talk('POST /echo HTTP/1.1'//NL//'Expect: 100-continue'//NL//'Content-Length: 2'//NL//NL, reply)
        call check(reply == 'HTTP/1.1 100 Continue'//NL//NL, 'the server asks for the body')
        call talk('garbage'//NL//NL, reply)
        call check(index(reply, 'HTTP/1.1 400 ') == 1 .and. index(reply, 'Connection: close') > 0, 'no request')
        call talk('GET / HTTP/1.1'//NL//'X: '//repeat('a', 70000), reply)
        call check(index(reply, 'HTTP/1.1 431 ') == 1, 'too long a head')
        call talk('GET / HTTP/1.1'//NL//NL//'x', reply, finish=.true.)
        call check(index(reply, '<p>ink</p>') > 0, 'half a request after a whole one')
    end subroutine by_hand

    logical function in_order(text, a, b, c)
        character(len=*), intent(in) :: text, a, b, c
        in_order = index(text, a) > 0 .and. index(text, b) > index(text, a) .and. &
            index(text, c, back=.true.) > index(text, b)
    end function in_order

    subroutine many()
        !! Connections that say nothing hold up nobody, and are closed.
        integer, parameter :: N = 200
        type(connection_t) :: silent(N)
        type(http_message_t) :: answer
        character(len=:), allocatable :: part
        integer(int64) :: start
        integer :: i, n_closed
        do i = 1, N
            call network_connect(silent(i), '127.0.0.1', port, status, 10*SECOND)
            call network_send(silent(i), 'GET / HT', status)
        end do
        start = time_steady()
        call ask('GET', '/', answer)
        call check(answer%status == 200 .and. time_steady() - start < SECOND/2, 'an answer besides silent guests')
        n_closed = 0
        do i = 1, N
            call network_receive(silent(i), part, status, 5*SECOND)
            if (len(part) == 0 .and. status%code /= STD_ERR_BUSY) n_closed = n_closed + 1
            call network_close(silent(i), status)
        end do
        call check(n_closed == N, 'silent guests are sent away')
    end subroutine many

    subroutine events()
        type(connection_t) :: stream(2)
        type(event_reader_t) :: reader(2)
        type(http_parser_t) :: parser(2)
        type(http_message_t) :: answer
        character(len=:), allocatable :: got
        integer :: i
        do i = 1, 2
            parser(i)%answers = .true.
            call network_connect(stream(i), '127.0.0.1', port, status, 10*SECOND)
            call network_send(stream(i), 'GET /events HTTP/1.1'//NL//NL, status)
            call next_event(stream(i), parser(i), reader(i), got)
            call check(got == 'message=welcome', 'the first event')
        end do
        call file_write_all(root//'/news/one', 'x', status)
        do i = 1, 2
            do
                ! the new file has another name before it is complete
                call next_event(stream(i), parser(i), reader(i), got)
                if (got == 'change=one' .or. len(got) == 0) exit
            end do
            call check(got == 'change=one', 'an event for all after a change')
        end do
        call network_close(stream(1), status)
        ! longer than the patience with a guest that rests
        call time_sleep(1500*MILLISECOND)
        call file_write_all(root//'/news/two', 'x', status)
        do
            call next_event(stream(2), parser(2), reader(2), got)
            if (got == 'change=two' .or. len(got) == 0) exit
        end do
        call check(got == 'change=two', 'a stream goes on when another ends')
        call network_close(stream(2), status)

        call network_connect(stream(1), '127.0.0.1', port, status, 10*SECOND)
        call network_send(stream(1), 'GET /late HTTP/1.1'//NL//NL, status)
        call time_sleep(1500*MILLISECOND)
        call ask('GET', '/now', answer)
        call check(answer%status == 204, 'an answer without a body')
        call network_receive(stream(1), got, status, 5*SECOND)
        call check(index(got, NL//'at last') > 0, 'an answer that the program gives later')
        call network_close(stream(1), status)
    end subroutine events

    subroutine next_event(stream, parser, reader, got)
        type(connection_t), intent(in) :: stream
        type(http_parser_t), intent(inout) :: parser
        type(event_reader_t), intent(inout) :: reader
        character(len=:), allocatable, intent(out) :: got
        type(http_message_t) :: message
        character(len=:), allocatable :: text, data, name
        logical :: found
        integer :: state, code
        got = ''
        do
            call reader%next(data, found, name)
            if (found) then
                got = name//'='//data
                return
            end if
            call network_receive(stream, text, status, 5*SECOND)
            if (.not. status%ok() .or. len(text) == 0) return
            call parser%add(text)
            call parser%next(message, state)
            call parser%take(code, text)
            call reader%add(text)
        end do
    end subroutine next_event

    subroutine failures()
        type(http_message_t) :: request, answer
        type(web_client_t) :: client
        integer(int64) :: start
        call web_ask('ftp://127.0.0.1/', request, answer, status)
        call check(status%code == STD_ERR_UNSUPPORTED, 'no ftp')
        call web_ask('nonsense', request, answer, status)
        call check(.not. status%ok(), 'no URL')
        start = time_steady()
        call web_ask(base//'/late', request, answer, status, SECOND/5)
        call check(status%code == STD_ERR_BUSY .and. time_steady() - start < 2*SECOND, 'an answer that does not come')
        call client_open(client, '127.0.0.1', port)
        client%most_body = 1000
        request%method = 'GET'
        request%target = '/big'
        call client_ask(client, request, answer, status)
        call check(.not. status%ok() .and. .not. client%is_open, 'a longer answer than expected')
        call client_close(client)
        call client_open(client, '192.0.2.1', 80)            ! for documents only (RFC 5737), so nobody answers there
        client%connect_limit = SECOND/5
        start = time_steady()
        call client_ask(client, request, answer, status, 5*SECOND)
        call check(.not. status%ok() .and. time_steady() - start < 2*SECOND, 'a computer that is switched off')
    end subroutine failures

    subroutine idle_lines()
        !! A line on which nothing moves, and a slow one that does.
        type(listener_t), target :: listener
        type(http_message_t) :: request, answer
        type(web_client_t) :: client
        type(background_t) :: other
        integer(int64) :: start

        call network_listen(listener, 0, status)
        call check(status%ok(), 'a place to listen')
        call client_open(client, '127.0.0.1', listener%port)
        client%idle_limit = SECOND
        request%method = 'PUT'
        request%target = '/'
        request%body = repeat('x', 16777216)
        start = time_steady()
        call client_ask(client, request, answer, status, 60*SECOND)      ! nobody reads
        call check(status%code == STD_ERR_BUSY .and. time_steady() - start >= SECOND .and. &
            time_steady() - start < 5*SECOND, 'a server that takes no more')
        call network_close(listener, status)

        call network_listen(listener, 0, status)
        call background_start(other, drip, c_loc(listener))
        call client_open(client, '127.0.0.1', listener%port)
        client%idle_limit = SECOND
        request%method = 'GET'
        deallocate (request%body)
        start = time_steady()
        call client_ask(client, request, answer, status, 60*SECOND)
        call check(status%ok() .and. time_steady() - start > 2*SECOND, 'a slow answer')
        if (status%ok()) call check(answer%body == repeat('y', 10), 'the body of a slow answer')
        start = time_steady()
        call client_ask(client, request, answer, status, 60*SECOND)
        call check(status%code == STD_ERR_BUSY .and. time_steady() - start < 5*SECOND, 'an answer that stops')
        call background_wait(other)
        call network_close(listener, status)
    end subroutine idle_lines

    subroutine ended_request()
        !! Another thread ends a long request while its body is sent.
        type(listener_t), target :: listener
        type(http_message_t) :: request, answer
        type(web_client_t) :: client
        type(background_t) :: other
        integer(int64) :: start

        call network_listen(listener, 0, status)
        call background_start(other, sip, c_loc(listener))
        call client_open(client, '127.0.0.1', listener%port)
        client%is_over => is_over
        request%method = 'PUT'
        request%target = '/'
        request%body = repeat('x', 67108864)
        start = time_steady()
        call client_ask(client, request, answer, status, 60*SECOND)
        call check(status%code == STD_ERR_BUSY .and. .not. client%is_open .and. time_steady() - start < 3*SECOND, &
            'a request that is ended')
        call background_wait(other)
        call network_close(listener, status)
    end subroutine ended_request

    subroutine sip(context)
        !! Takes a little of a request, tells that it is over, and goes on slowly.
        type(c_ptr), intent(in) :: context
        type(listener_t), pointer :: listener
        type(connection_t) :: connection
        character(len=:), allocatable :: text
        type(status_t) :: state
        integer :: i

        call c_f_pointer(context, listener)
        call network_accept(connection, listener, state, 10*SECOND)
        do i = 1, 200
            if (i == 10) is_over = .true.
            if (state%ok()) call network_receive(connection, text, state, SECOND)
            if (.not. state%ok()) exit
            if (len(text) == 0) exit
            call time_sleep(20*MILLISECOND)
        end do
        call network_close(connection, state)
    end subroutine sip

    subroutine drip(context)
        !! Ten bytes in more than two seconds, and to the next request only half
        !! of the answer, until the client goes.
        type(c_ptr), intent(in) :: context
        type(listener_t), pointer :: listener
        type(connection_t) :: guest
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: i

        call c_f_pointer(context, listener)
        call network_accept(guest, listener, status, 10*SECOND)
        call network_receive(guest, text, status, 10*SECOND)
        call network_send(guest, 'HTTP/1.1 200 OK'//NL//'Content-Length: 10'//NL//NL, status)
        do i = 1, 10
            call time_sleep(250*MILLISECOND)
            call network_send(guest, 'y', status)
        end do
        call network_receive(guest, text, status, 10*SECOND)
        call network_send(guest, 'HTTP/1.1 200 OK'//NL//'Content-Length: 10'//NL//NL//'yyyyy', status)
        call network_receive(guest, text, status, 20*SECOND)
        call network_close(guest, status)
    end subroutine drip

end program test_server
