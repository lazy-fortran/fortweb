program test_tls
    !! The client with https against the server of Python.
    use, intrinsic :: iso_c_binding, only: c_loc
    use, intrinsic :: iso_fortran_env, only: int64
    use fortcrypt, only: trust_add_file, trust_t
    use fortstd_program, only: job_t, program_close, program_start, program_t
    use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_IO
    use fortstd_system, only: file_read_all, folder_create_temporary, folder_remove_tree, time_sleep
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_client
    use fortweb_fetch
    use fortweb_message, only: http_message_t
    use fortweb_tls, only: tls_cover
    implicit none

    type(test_suite_t) :: suite
    type(program_t) :: run
    type(status_t) :: status
    type(trust_t), target :: trust
    character(len=:), allocatable :: folder, port

    call test_suite_init(suite, 'fortweb_tls')
    call begin()
    call answers()
    call one_connection()
    call refused()
    call many()
    call program_close(run, status)
    call folder_remove_tree(folder, status)
    deallocate (folder, port)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine begin()
        type(job_t) :: job
        integer :: tries

        call folder_create_temporary('fortweb-tls', folder, status)
        job%program = 'python3'
        call job%arguments%push('-I')
        call job%arguments%push('test/tls_server.py')
        call job%arguments%push(folder)
        if (status%ok()) call program_start(run, job, status)
        if (.not. status%ok()) error stop 'the test needs python3 and openssl'
        do tries = 1, 200
            call time_sleep(50000000_int64)
            call file_read_all(folder//'/port', port, status)
            if (status%ok()) exit
        end do
        if (status%ok()) call trust_add_file(trust, folder//'/site.pem', status)
        if (.not. status%ok()) error stop 'tls_server.py does not start'
    end subroutine begin

    subroutine ask(target, answer)
        character(len=*), intent(in) :: target
        type(http_message_t), intent(out) :: answer
        type(http_message_t) :: request

        call web_ask('https://localhost:'//port//target, request, answer, status, trust=trust)
    end subroutine ask

    subroutine answers()
        type(http_message_t) :: answer

        call ask('/', answer)
        call test_assert(suite, status%ok(), 'an answer with https')
        if (status%ok()) call test_assert(suite, answer%body == '1 localhost:'//port, 'the right answer')
        call ask('/large', answer)
        call test_assert(suite, status%ok(), 'a large answer')
        if (status%ok()) call test_assert(suite, answer%body == repeat('0123456789', 100000), 'the right large answer')
        call ask('/end', answer)
        call test_assert(suite, status%ok(), 'an answer that ends with the connection')
        if (status%ok()) call test_assert(suite, answer%body == '1 localhost:'//port, 'the right answer until the end')
        call ask('/cut', answer)
        call test_assert(suite, status%code == STD_ERR_IO, 'an answer that may be cut')
    end subroutine answers

    subroutine one_connection()
        type(web_client_t) :: client
        type(http_message_t) :: request, answer
        integer :: k, number
        logical :: is_right

        read (port, *) number
        call client_open(client, 'localhost', number, tls_cover, c_loc(trust))
        request%target = '/'
        is_right = .true.
        do k = 1, 3
            call client_ask(client, request, answer, status)
            is_right = is_right .and. status%ok() .and. client%is_open
            if (is_right) is_right = answer%body == achar(48 + k)//' localhost:'//port
        end do
        call test_assert(suite, is_right, 'three requests over one connection')
        call client_close(client)
        call client_ask(client, request, answer, status)
        call test_assert(suite, status%ok(), 'the client connects again')
        call client_close(client)
    end subroutine one_connection

    subroutine refused()
        type(http_message_t) :: request, answer
        type(trust_t) :: nobody

        call web_ask('https://127.0.0.1:'//port//'/', request, answer, status, trust=trust)
        call test_assert(suite, status%code == STD_ERR_DENIED, 'another name than in the certificate')
        call web_ask('https://localhost:'//port//'/', request, answer, status, trust=nobody)
        call test_assert(suite, status%code == STD_ERR_DENIED, 'an unknown authority')
        call web_ask('https://localhost:'//port//'/', request, answer, status)
        call test_assert(suite, .not. status%ok(), 'an authority that the system does not know')
    end subroutine refused

    subroutine many()
        !! Fifty requests at once, one that is cut and one to a name that the certificate does not have.
        type(web_fetcher_t) :: fetcher
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        integer :: k, whole
        logical :: found

        call fetch_open(fetcher, status, cover=tls_cover, cover_context=c_loc(trust))
        do k = 1, 52
            request%tag = k
            request%url = 'https://localhost:'//port//'/large'
            if (k == 51) request%url = 'https://localhost:'//port//'/cut'
            if (k == 52) request%url = 'https://127.0.0.1:'//port//'/'
            call fetch_start(fetcher, request)
        end do
        whole = 0
        do k = 1, 52
            call fetch_next(fetcher, answer, found, 20000000000_int64)
            if (.not. found) exit
            if (answer%tag <= 50) then
                if (.not. (answer%status%ok() .and. answer%is_whole)) cycle
                if (answer%body == repeat('0123456789', 100000)) whole = whole + 1
            else if (answer%tag == 51) then
                call test_assert(suite, .not. answer%is_whole, 'many: an answer that may be cut')
            else
                call test_assert(suite, answer%status%code == STD_ERR_DENIED, 'many: another name than in the certificate')
            end if
        end do
        call test_assert(suite, whole == 50, 'fifty answers at once')
        call fetch_close(fetcher)
    end subroutine many

end program test_tls
