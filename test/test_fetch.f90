module fetch_cases
    !! Against the hub, and against a server of a few lines that says whatever
    !! the test wants.
    use, intrinsic :: iso_c_binding, only: c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_DENIED, STD_ERR_FORMAT, STD_ERR_IO, STD_ERR_UNSUPPORTED
    use fortstd_system, only: time_sleep
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_exchange, only: web_flow_t
    use fortweb_fetch
    use fortweb_hub
    use hub_site
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=2), parameter :: NL = achar(13)//achar(10)
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(web_hub_t) :: hub
    type(web_fetcher_t) :: fetcher
    type(listener_t) :: listener
    integer(int64) :: seed = 4711

    type, extends(web_flow_t) :: summing_t
        integer(int64) :: n = 0
        logical :: is_closed = .false., has_ended = .false.
    contains
        procedure :: take => summing_take
        procedure :: close => summing_close
    end type summing_t

contains

    subroutine summing_take(self, piece, is_last)
        class(summing_t), intent(inout) :: self
        character(len=*), intent(in) :: piece
        logical, intent(in) :: is_last

        self%n = self%n + len(piece)
        self%has_ended = is_last
    end subroutine summing_take

    subroutine summing_close(self)
        class(summing_t), intent(inout) :: self

        self%is_closed = .true.
    end subroutine summing_close

    logical function not_this(address, context)
        character(len=*), intent(in) :: address
        type(c_ptr), intent(in) :: context

        associate (unused => context); end associate
        not_this = address /= '127.0.0.2'
    end function not_this

    subroutine url_of(port, path, url, scheme)
        integer, intent(in) :: port
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: url
        character(len=*), intent(in), optional :: scheme
        character(len=6) :: number

        write (number, '(i0)') port
        url = '://127.0.0.1:'//trim(number)//path
        if (present(scheme)) then
            url = scheme//url
        else
            url = 'http'//url
        end if
    end subroutine url_of

    subroutine fetch(request, answer)
        type(fetch_request_t), intent(in) :: request
        type(fetch_answer_t), intent(out) :: answer
        logical :: found

        call fetch_start(fetcher, request)
        call fetch_next(fetcher, answer, found, 20*SECOND)
        call test_assert(suite, found, 'an answer came')
        if (.not. allocated(answer%body)) answer%body = ''
    end subroutine fetch

    subroutine delays()
        !! An answer to a bulk request is no delay, all others are one.
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        type(web_numbers_t) :: before, after
        character(len=5), parameter :: PATHS(4) = [character(len=5) :: '/bulk', '/', '/bulk', '/bulk']
        integer :: k

        do                                      ! the hub counts after the answer has left
            call hub_numbers(hub, before)
            call time_sleep(SECOND/2)
            call hub_numbers(hub, after)
            if (after%requests == before%requests) exit
        end do
        do k = 1, size(PATHS)
            call url_of(hub%port, trim(PATHS(k)), request%url)
            call fetch(request, answer)
        end do
        do k = 1, 100
            call hub_numbers(hub, after)
            if (after%requests - before%requests >= 4) exit
            call time_sleep(SECOND/10)
        end do
        call test_assert(suite, after%requests - before%requests == 4, 'four requests')
        call test_assert(suite, sum(after%delays - before%delays) == 1, 'one of them with a delay')
    end subroutine delays

    subroutine simple()
        type(fetch_request_t) :: request, post, other
        type(fetch_answer_t) :: answer
        type(web_numbers_t) :: before, after
        character(len=:), allocatable :: value
        integer :: k

        call hub_numbers(hub, before)
        call url_of(hub%port, '/header', request%url)
        call request%set('X-Question', 'why'//NL//'Evil: 1')
        do k = 1, 3
            request%tag = k
            call fetch(request, answer)
            call answer%header('X-Answer', value)
            call test_assert(suite, answer%status%ok() .and. answer%code == 204 .and. answer%tag == k .and. &
                value == 'why' .and. answer%is_whole, 'header lines')
            call test_assert(suite, answer%time_connected > 0, 'connected, also over the same connection')
        end do
        post%method = 'POST'
        post%body = repeat('0123456789', 90000)
        call url_of(hub%port, '/echo', post%url)
        call fetch(post, answer)
        call test_assert(suite, answer%body == post%body .and. len(answer%body) == 900000, 'a body there and back')
        call test_assert(suite, answer%address == '127.0.0.1', 'address')
        call url_of(hub%port, '/lines', other%url)
        call fetch(other, answer)
        call test_assert(suite, len(answer%body) == 700000 .and. answer%is_whole, 'chunks')
        call test_assert(suite, answer%body(699994:) == '100000'//new_line('a'), 'to the last line')
        other%method = 'HEAD'
        call fetch(other, answer)
        call test_assert(suite, answer%code == 200 .and. len(answer%body) == 0 .and. answer%is_whole, 'HEAD')
        call hub_numbers(hub, after)
        call test_assert(suite, after%connections - before%connections == 1, 'all over one connection')
        other%method = 'GET'
        other%most_body = 100000
        call fetch(other, answer)
        call test_assert(suite, answer%status%ok() .and. len(answer%body) == 100000 .and. .not. answer%is_whole, &
            'cut where the request says')
        call url_of(hub%port, '/broken', request%url)
        call fetch(request, answer)
        call test_assert(suite, answer%status%code == STD_ERR_IO .and. answer%code == 200 .and. &
            .not. answer%is_whole, 'an answer that breaks off')
    end subroutine simple

    subroutine into_a_flow()
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        type(summing_t) :: flow

        call url_of(hub%port, '/long', request%url)
        request%flow = flow
        call fetch(request, answer)
        select type (own => answer%flow)
        type is (summing_t)
            call test_assert(suite, own%n == 16000000 .and. own%is_closed .and. own%has_ended, 'a body in pieces')
        class default
            call test_assert(suite, .false., 'the flow comes back')
        end select
    end subroutine into_a_flow

    subroutine many()
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        logical :: has_come(3000), found
        integer :: k, n_right

        call url_of(hub%port, '/?name=x', request%url)
        do k = 1, size(has_come)
            request%tag = k
            call fetch_start(fetcher, request)
        end do
        call test_assert(suite, fetch_running(fetcher) == size(has_come), 'all at once')
        has_come = .false.
        n_right = 0
        do k = 1, size(has_come)
            call fetch_next(fetcher, answer, found, 20*SECOND)
            if (.not. found) exit
            has_come(answer%tag) = .true.
            if (answer%status%ok() .and. answer%body == 'hello x') n_right = n_right + 1
        end do
        call test_assert(suite, all(has_come) .and. n_right == size(has_come), 'each has its answer')
        call test_assert(suite, fetch_running(fetcher) == 0, 'nothing is left')
    end subroutine many

    ! the server that says what the test wants

    subroutine say(request, words, answer)
        type(fetch_request_t), intent(in) :: request
        character(len=*), intent(in) :: words
        type(fetch_answer_t), intent(out) :: answer
        type(connection_t) :: guest
        logical :: found

        call fetch_start(fetcher, request)
        call welcome(guest)
        call network_send(guest, words, status, SECOND)
        call network_close(guest, status)
        call fetch_next(fetcher, answer, found, 5*SECOND)
        if (.not. allocated(answer%body)) answer%body = ''
    end subroutine say

    subroutine welcome(guest)
        !! Until the request is there. The fetcher only works when it is asked
        !! for answers.
        type(connection_t), intent(out) :: guest
        type(fetch_answer_t) :: answer
        character(len=:), allocatable :: text
        logical :: found
        integer :: k

        do k = 1, 2000
            call fetch_next(fetcher, answer, found, SECOND/1000)
            call network_accept(guest, listener, status, 0_int64)
            if (status%ok()) exit
        end do
        do k = 1, 2000
            call fetch_next(fetcher, answer, found, SECOND/1000)
            call network_receive(guest, text, status, SECOND/1000)
            if (status%ok()) exit
        end do
    end subroutine welcome

    subroutine wrong_servers()
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer

        call url_of(listener%port, '/', request%url)
        call say(request, 'HTTP/1.1 103 Early Hints'//NL//'Link: a'//NL//NL//'HTTP/1.1 200 OK'//NL// &
            'Content-Length: 2'//NL//NL//'ok', answer)
        call test_assert(suite, answer%code == 200 .and. answer%body == 'ok' .and. answer%is_whole, 'hints come first')
        call say(request, 'HTTP/1.0 200 OK'//NL//NL//'to the end', answer)
        call test_assert(suite, answer%body == 'to the end' .and. answer%is_whole, 'a body without a size')
        call say(request, 'HTTP/1.1 200 OK'//NL//'Content-Length: 20'//NL//NL//'half', answer)
        call test_assert(suite, answer%status%code == STD_ERR_IO .and. answer%body == 'half' .and. .not. answer%is_whole, &
            'a body that ends too early')
        call say(request, 'HTTP/1.1 200 OK'//NL//'Content-Length: 4000000000000'//NL//NL//'half', answer)
        call test_assert(suite, answer%status%code == STD_ERR_IO .and. answer%body == 'half', 'a size that is a lie')
        call say(request, 'HTTP/1.1 200 OK'//NL//'Content-Length: 2'//NL//'Content-Length: 3'//NL//NL//'abc', answer)
        call test_assert(suite, answer%status%code == STD_ERR_FORMAT .and. answer%code == 0, 'two sizes')
        call say(request, 'SSH-2.0-x'//NL//NL, answer)
        call test_assert(suite, answer%status%code == STD_ERR_FORMAT, 'another protocol')
        call say(request, 'HTTP/1.1 200 OK'//NL//'X: '//repeat('a', 70000), answer)
        call test_assert(suite, answer%status%code == STD_ERR_FORMAT, 'a head without an end')
        call say(request, '', answer)
        call test_assert(suite, answer%status%code == STD_ERR_IO, 'no answer')
    end subroutine wrong_servers

    subroutine stale_connection(method, is_repeated)
        !! The server closes a connection that rests just when the next request
        !! comes, before the fetcher has noticed.
        character(len=*), intent(in) :: method
        logical, intent(in) :: is_repeated
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        type(connection_t) :: guest
        logical :: found

        call url_of(listener%port, '/', request%url)
        call fetch_start(fetcher, request)
        call welcome(guest)
        call network_send(guest, 'HTTP/1.1 200 OK'//NL//'Content-Length: 1'//NL//NL//'1', status, SECOND)
        call fetch_next(fetcher, answer, found, 5*SECOND)
        call test_assert(suite, answer%body == '1', 'first answer')
        call network_close(guest, status)
        request%method = method
        if (is_repeated) then
            call say(request, 'HTTP/1.1 200 OK'//NL//'Content-Length: 1'//NL//NL//'2', answer)
            call test_assert(suite, answer%status%ok() .and. answer%body == '2', 'asked again on a new connection')
        else
            call fetch(request, answer)
            call test_assert(suite, .not. answer%status%ok(), method//' may have done something, so not again')
            call test_assert(suite, answer%time_connected > 0, 'it was connected')
        end if
    end subroutine stale_connection

    subroutine refused()
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        type(listener_t) :: unused
        integer :: port

        call url_of(listener%port, '/', request%url)
        request%url = 'http://127.0.0.2'//request%url(17:)
        call fetch(request, answer)
        call test_assert(suite, answer%status%code == STD_ERR_DENIED, 'an address that is not allowed')
        call network_accept_nobody()
        request%url = 'ftp://127.0.0.1/'
        call fetch(request, answer)
        call test_assert(suite, answer%status%code == STD_ERR_UNSUPPORTED, 'another scheme')
        request%url = 'http://a b/'
        call fetch(request, answer)
        call test_assert(suite, .not. answer%status%ok(), 'not a URL')
        call network_listen(unused, 0, status)
        port = unused%port
        call network_close(unused, status)
        call url_of(port, '/', request%url)
        call fetch(request, answer)
        call test_assert(suite, .not. answer%status%ok() .and. answer%code == 0, 'nobody listens')
        call test_assert(suite, answer%time_connected == 0, 'never connected')

    contains

        subroutine network_accept_nobody()
            type(connection_t) :: guest

            call network_accept(guest, listener, status, SECOND/10)
            call test_assert(suite, status%code == STD_ERR_BUSY, 'and nobody came')
        end subroutine network_accept_nobody
    end subroutine refused

    subroutine late()
        !! A server that says nothing.
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        type(fetch_limits_t) :: limits

        call fetch_close(fetcher)
        limits%idle = SECOND
        call fetch_open(fetcher, status, limits)
        call url_of(listener%port, '/', request%url)
        call fetch(request, answer)
        call test_assert(suite, answer%status%code == STD_ERR_BUSY .and. answer%time_ended > SECOND/2 .and. &
            answer%time_ended < 3*SECOND, 'a server that says nothing')
    end subroutine late

    integer function pick(n)
        integer, intent(in) :: n

        seed = modulo(seed*48271_int64, 2147483647_int64)
        pick = 1 + int(modulo(seed/7, int(n, int64)))
    end function pick

    subroutine damaged()
        !! Whatever comes, there is one answer to each request.
        character(len=*), parameter :: GOOD = 'HTTP/1.1 200 OK'//NL//'Content-Type: a'//NL// &
            'Transfer-Encoding: chunked'//NL//NL//'5'//NL//'abcde'//NL//'1a;x'//NL//'abcdefghijklmnopqrstuvwxyz'//NL// &
            '0'//NL//'T: 1'//NL//NL
        character(len=len(GOOD)) :: text
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        integer :: k, i, n_good, n_bad

        call url_of(listener%port, '/', request%url)
        n_good = 0
        n_bad = 0
        do k = 1, 100
            text = GOOD
            do i = 1, pick(3)
                text(pick(len(text)):) = achar(pick(256) - 1)//text(pick(len(text)):)
            end do
            call say(request, text(:pick(len(text))), answer)
            if (answer%is_whole) n_good = n_good + 1
            if (.not. answer%status%ok()) n_bad = n_bad + 1
        end do
        call test_assert(suite, n_good + n_bad == 100 .and. n_bad > 50, 'damaged answers')
        call say(request, GOOD, answer)
        call test_assert(suite, answer%body == 'abcdeabcdefghijklmnopqrstuvwxyz', 'and a good one after them')
    end subroutine damaged

    subroutine covered()
        type(web_hub_t) :: secret
        type(web_fetcher_t) :: own
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: answer
        integer :: k
        logical :: found

        call hub_open(secret, site_answer, status, loops=1, workers=1, early=site_early, cover=new_mask)
        call fetch_open(own, status, cover=new_mask)
        request%method = 'POST'
        request%body = repeat('abcdefghij', 80000)
        call url_of(secret%port, '/echo', request%url, 'https')
        do k = 1, 2
            call fetch_start(own, request)
            call fetch_next(own, answer, found, 10*SECOND)
            call test_assert(suite, answer%status%ok() .and. answer%is_whole, 'through a cover')
            if (allocated(answer%body)) &
                call test_assert(suite, answer%body == request%body, 'the same comes back')
        end do
        call fetch_start(own, request)
        call fetch_close(own)
        call hub_close(secret)
    end subroutine covered

end module fetch_cases

program test_fetch
    use fetch_cases

    call test_suite_init(suite, 'fetch')
    call hub_open(hub, site_answer, status, loops=2, workers=2, early=site_early)
    call network_listen(listener, 0, status)
    call fetch_open(fetcher, status, allows=not_this, lookups=2)
    call simple()
    call delays()
    call into_a_flow()
    call many()
    call wrong_servers()
    call stale_connection('GET', .true.)
    call stale_connection('POST', .false.)
    call refused()
    call damaged()
    call late()
    call covered()
    call fetch_close(fetcher)
    call hub_close(hub)
    call network_close(listener, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_fetch
