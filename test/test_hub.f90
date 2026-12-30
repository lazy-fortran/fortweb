module hub_cases
    !! The other side writes and reads plain texts, without our own parser.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network
    use fortstd_status, only: status_t
    use fortstd_system, only: time_sleep, time_steady
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_hub
    use hub_site
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=2), parameter :: NL = achar(13)//achar(10)
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(web_hub_t) :: hub

contains

    subroutine check(is_right, what, detail)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        character(len=*), intent(in), optional :: detail

        if (present(detail) .and. .not. is_right) then
            call test_assert(suite, is_right, what, detail(:min(300, len(detail))))
        else
            call test_assert(suite, is_right, what)
        end if
    end subroutine check

    subroutine connect(guest)
        type(connection_t), intent(out) :: guest

        call network_connect(guest, '127.0.0.1', hub%port, status, 5*SECOND)
        if (.not. status%ok()) call check(.false., 'connect', status%message)
    end subroutine connect

    subroutine read_until(guest, wanted, text, limit)
        !! Until `wanted` has come, or the end if it is empty.
        type(connection_t), intent(in) :: guest
        character(len=*), intent(in) :: wanted
        character(len=:), allocatable, intent(out) :: text
        integer(int64), intent(in), optional :: limit
        character(len=:), allocatable :: part
        integer(int64) :: longest

        longest = 10*SECOND
        if (present(limit)) longest = limit
        text = ''
        do
            if (len(wanted) > 0 .and. index(text, wanted) > 0) exit
            call network_receive(guest, part, status, longest)
            if (.not. status%ok() .or. len(part) == 0) exit
            text = text//part
        end do
    end subroutine read_until

    subroutine ask(question, answer)
        !! On a connection of its own, which the server closes.
        character(len=*), intent(in) :: question
        character(len=:), allocatable, intent(out) :: answer
        type(connection_t) :: guest

        call connect(guest)
        call network_send(guest, question, status, 10*SECOND)
        call read_until(guest, '', answer)
        call network_close(guest, status)
    end subroutine ask

    subroutine get(target, answer)
        character(len=*), intent(in) :: target
        character(len=:), allocatable, intent(out) :: answer

        call ask('GET '//target//' HTTP/1.1'//NL//'Host: x'//NL//'Connection: close'//NL//NL, answer)
    end subroutine get

    subroutine body_of(answer, body)
        character(len=*), intent(in) :: answer
        character(len=:), allocatable, intent(out) :: body

        body = ''
        if (index(answer, NL//NL) > 0) body = answer(index(answer, NL//NL) + 4:)
    end subroutine body_of

    subroutine simple()
        character(len=:), allocatable :: answer, body

        call get('/?a=1&name=J%C3%B6rg+x', answer)
        call check(index(answer, 'HTTP/1.1 200 OK'//NL//'Date: ') == 1, 'status line and date', answer)
        call check(index(answer, NL//'Content-Length: 13'//NL) > 0, 'size', answer)
        call check(index(answer, NL//'Connection: close'//NL) > 0, 'the end is told')
        call body_of(answer, body)
        call check(body == 'hello J'//achar(195)//achar(182)//'rg x', 'value of the query', body)
        call ask('HEAD / HTTP/1.1'//NL//'Host: x'//NL//'Connection: close'//NL//NL, answer)
        call check(index(answer, 'Content-Length: 6'//NL) > 0, 'HEAD tells the size', answer)
        call body_of(answer, body)
        call check(len(body) == 0, 'and has no body')
        call ask('GET /header HTTP/1.1'//NL//'x-qUESTION:  a b '//NL//'Connection: close'//NL//NL, answer)
        call check(index(answer, 'X-Answer: a b'//NL) > 0, 'a header line', answer)
        call check(index(answer, 'Content-Length') == 0, 'no size without a body')
        call get('/nowhere', answer)
        call check(index(answer, 'HTTP/1.1 404 Not Found') == 1, 'nothing there')
        call ask('GET / HTTP/1.0'//NL//NL, answer)
        call check(index(answer, 'Connection: close') > 0, 'an old client gets one answer')
        call get('/address', answer)
        call body_of(answer, body)
        call check(body == '127.0.0.1', 'address of the client', body)
        call get('/long', answer)
        call body_of(answer, body)
        call check(len(body) == 16000000 .and. body == repeat('0123456789abcdef', 1000000), 'a long answer is whole')
    end subroutine simple

    subroutine kept_connection()
        type(connection_t) :: guest
        character(len=:), allocatable :: answer
        character(len=*), parameter :: POST = 'POST /echo HTTP/1.1'//NL//'Host: x'//NL
        integer :: i, n

        call connect(guest)
        ! three at once, a body with a size, one in chunks and none
        call network_send(guest, POST//'Content-Length: 5'//NL//NL//'first'//POST//'Transfer-Encoding: chunked'// &
            NL//NL//'3;x=y'//NL//'sec'//NL//'A'//NL//'ond part 2'//NL//'0'//NL//'Trailer: x'//NL//NL// &
            'GET /?name=third HTTP/1.1'//NL//NL, status)
        call read_until(guest, 'hello third', answer)
        call check(index(answer, 'first') > 0 .and. index(answer, 'first') < index(answer, 'second part 2') .and. &
            index(answer, 'second part 2') < index(answer, 'hello third'), 'answers in the order of the requests', &
            answer)
        ! one byte at a time
        answer = POST//'Content-Length: 4'//NL//NL//'slow'
        do i = 1, len(answer)
            call network_send(guest, answer(i:i), status)
            if (modulo(i, 7) == 0) call time_sleep(SECOND/1000)
        end do
        call read_until(guest, NL//NL//'slow', answer)
        call check(index(answer, NL//NL//'slow') > 0, 'a request in single bytes')
        call network_send(guest, POST//'Expect: 100-continue'//NL//'Content-Length: 2'//NL//NL, status)
        call read_until(guest, NL//NL, answer)
        call check(answer == 'HTTP/1.1 100 Continue'//NL//NL, 'the client may go on', answer)
        call network_send(guest, 'ok', status)
        call read_until(guest, NL//NL//'ok', answer)
        call check(index(answer, 'HTTP/1.1 200') == 1, 'and gets its answer', answer)
        n = 0
        do i = 1, 1000
            call network_send(guest, 'GET /header HTTP/1.1'//NL//'X-Question: '//achar(65 + modulo(i, 26))//NL//NL, &
                status)
            call read_until(guest, NL//NL, answer)
            if (index(answer, 'X-Answer: '//achar(65 + modulo(i, 26))//NL) > 0) n = n + 1
        end do
        call check(n == 1000, 'a thousand requests on one connection')
        call network_close(guest, status)
    end subroutine kept_connection

    subroutine refusals()
        character(len=*), parameter :: POST = 'POST /echo HTTP/1.1'//NL

        call refused('nonsense'//NL//NL, '400', 'no request')
        call refused('GET / HTTP/2.0'//NL//NL, '505', 'another version')
        call refused('GET http://x/ HTTP/1.1'//NL//NL, '400', 'a target for a proxy')
        call refused('GET / HTTP/1.1'//NL//'a b: c'//NL//NL, '400', 'a blank in a name')
        call refused('GET / HTTP/1.1'//NL//'a: b'//achar(10)//'c: d'//NL//NL, '400', 'a hidden line')
        call refused(POST//'Content-Length: 3'//NL//'Content-Length: 4'//NL//NL//'abcd', '400', 'two sizes')
        call refused(POST//'Content-Length: 3'//NL//'Transfer-Encoding: chunked'//NL//NL//'0'//NL//NL, '400', &
            'a size and chunks')
        call refused(POST//'Content-Length: -3'//NL//NL, '400', 'a negative size')
        call refused(POST//'Content-Length: 99999999999999'//NL//NL, '413', 'a huge body')
        call refused(POST//'Transfer-Encoding: chunked'//NL//NL//'fffffffffffff'//NL//'x', '413', 'a huge chunk')
        call refused(POST//'Transfer-Encoding: chunked'//NL//NL//'zz'//NL, '400', 'no size of a chunk')
        call refused(POST//'Transfer-Encoding: gzip'//NL//NL, '501', 'an unknown coding')
        call refused('GET /'//repeat('a', 40000)//' HTTP/1.1'//NL//NL, '431', 'a long head')
        call refused('POST /forbidden HTTP/1.1'//NL//'Content-Length: 1000000'//NL//NL, '403', 'refused before the body')

    contains

        subroutine refused(question, code, what)
            character(len=*), intent(in) :: question, code, what
            character(len=:), allocatable :: answer

            call ask(question, answer)
            call check(index(answer, 'HTTP/1.1 '//code//' ') == 1, what//' is refused with '//code, answer)
        end subroutine refused
    end subroutine refusals

    subroutine workers()
        !! 20 slow requests do not hold up a quick one, and together they take
        !! as long as the workers need.
        type(connection_t) :: guests(20), quick
        character(len=:), allocatable :: answer
        integer(int64) :: start
        integer :: i, n

        do i = 1, size(guests)
            call connect(guests(i))
            call network_send(guests(i), 'GET /slow HTTP/1.1'//NL//NL, status)
        end do
        call time_sleep(SECOND/20)
        start = time_steady()
        call connect(quick)
        call network_send(quick, 'GET / HTTP/1.1'//NL//NL, status)
        call read_until(quick, 'hello', answer)
        call check(time_steady() - start < SECOND/5, 'a quick request does not wait for slow ones')
        n = 0
        do i = 1, size(guests)
            ! those who leave early do not disturb the others
            if (modulo(i, 5) /= 0) then
                call read_until(guests(i), 'at last', answer)
                if (index(answer, 'at last') > 0) n = n + 1
            end if
            call network_close(guests(i), status)
        end do
        call check(n == 16, 'all slow requests are answered')
        call network_close(quick, status)
    end subroutine workers

    subroutine streams(path)
        !! Bodies in pieces, both ways.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: answer, body, sent
        character(len=60) :: expected
        type(connection_t) :: guest
        integer(int64) :: sum
        integer :: i

        allocate (character(len=3000000) :: sent)
        sum = 0
        do i = 1, len(sent)
            sent(i:i) = achar(modulo(i/3 + i, 256))
            sum = modulo(sum + int(i, int64)*modulo(i/3 + i, 256), 1000000007_int64)
        end do
        write (expected, '(i0, 1x, i0)') len(sent), sum
        call ask('POST /upload'//path//' HTTP/1.1'//NL//'Connection: close'//NL//'Content-Length: 3000000'//NL//NL// &
            sent, answer)
        call body_of(answer, body)
        call check(body == expected, 'a long body arrives in order'//path, body)
        call get('/lines'//path//'?size=known', answer)
        call check(index(answer, 'Content-Length: 700000'//NL) > 0, 'a known size'//path)
        call body_of(answer, body)
        call check(are_lines(body), 'pieces in order'//path)
        call get('/lines'//path, answer)
        call check(index(answer, 'Transfer-Encoding: chunked'//NL) > 0, 'an unknown size'//path)
        call body_of(answer, body)
        call check(index(body, '1B58'//NL//'     1'//new_line('a')) == 1, 'a chunk with its size'//path, body)
        call check(index(body, '100000'//new_line('a')//NL//'0'//NL//NL) == len(body) - 13, 'and the last one'//path)
        call connect(guest)
        call network_send(guest, 'GET /lines'//path//' HTTP/1.1'//NL//NL, status)
        call network_receive(guest, answer, status, 5*SECOND)
        call network_close(guest, status)
    end subroutine streams

    logical function are_lines(text)
        character(len=*), intent(in) :: text
        character(len=7) :: line
        integer :: i

        are_lines = len(text) == 700000
        if (.not. are_lines) return
        do i = 1, 100000
            write (line, '(i6, a)') i, new_line('a')
            if (text(7*i - 6:7*i) /= line) are_lines = .false.
        end do
    end function are_lines

    subroutine followers()
        type(connection_t) :: guests(30)
        type(web_numbers_t) :: numbers
        character(len=:), allocatable :: text
        integer(int64) :: deadline
        integer :: i, n

        do i = 1, size(guests)
            call connect(guests(i))
            call network_send(guests(i), 'GET /events HTTP/1.1'//NL//NL, status)
            call read_until(guests(i), 'data: first'//achar(10)//achar(10), text)
        end do
        call check(index(text, 'Content-Type: text/event-stream'//NL) > 0, 'a stream of events', text)
        call wait_for_followers(30)
        call hub_tell(hub, 'other', 'not for them')
        call hub_tell(hub, 'news', 'two'//achar(10)//'lines', name='change')
        n = 0
        do i = 1, size(guests)
            call read_until(guests(i), 'data: lines'//achar(10)//achar(10), text)
            if (text == 'event: change'//achar(10)//'data: two'//achar(10)//'data: lines'//achar(10)//achar(10)) n = n + 1
        end do
        call check(n == 30, 'everybody gets the event, and only of the channel', text)
        call network_close(guests(1), status)
        call wait_for_followers(29)
        ! who does not read is dropped at some time
        do i = 1, 40
            call hub_tell(hub, 'news', repeat('x', 1000000))
        end do
        call wait_for_followers(0)
        call check(numbers%followers == 0, 'who does not read is dropped')
        do i = 2, size(guests)
            call network_close(guests(i), status)
        end do

    contains

        subroutine wait_for_followers(wanted)
            integer, intent(in) :: wanted

            deadline = time_steady() + 10*SECOND
            do while (time_steady() < deadline)
                call hub_numbers(hub, numbers)
                if (numbers%followers == wanted) return
                call time_sleep(SECOND/100)
            end do
            call check(.false., 'the number of followers')
        end subroutine wait_for_followers
    end subroutine followers

    subroutine slow_guests()
        !! With short limits, who dawdles is dropped, and an answer that nobody
        !! reads too.
        type(web_limits_t) :: limits
        type(connection_t) :: rests, begins, sends, reads, many(5)
        type(web_numbers_t) :: numbers
        integer(int64) :: start

        call hub_close(hub)
        limits%rest = 3*SECOND
        limits%head = SECOND
        limits%progress = SECOND
        limits%guests = 6
        call hub_open(hub, site_answer, status, limits=limits, loops=2, workers=2, early=site_early)
        call connect(rests)
        call connect(begins)
        call connect(sends)
        call connect(reads)
        call network_send(begins, 'GET / HT', status)
        call network_send(sends, 'POST /echo HTTP/1.1'//NL//'Content-Length: 100'//NL//NL//'x', status)
        call network_send(reads, 'GET /long HTTP/1.1'//NL//NL, status)
        start = time_steady()
        call check(ends(begins) < 2.5 .and. ends(sends) < 2.5, 'who does not finish a request is dropped')
        call check(ends(rests) > 2.5, 'who rests may stay longer')
        call hub_numbers(hub, numbers)
        call check(numbers%guests == 0, 'who does not read is dropped too')
        call connect_many()
        call hub_close(hub)

    contains

        real function ends(guest)
            type(connection_t), intent(inout) :: guest
            character(len=:), allocatable :: text

            call read_until(guest, '', text)
            ends = real(time_steady() - start)/real(SECOND)
            call network_close(guest, status)
        end function ends

        subroutine connect_many()
            type(connection_t) :: guest
            integer :: i

            do i = 1, 5
                call connect(many(i))
                call network_send(many(i), 'GET / HT', status)
            end do
            call connect(guest)
            call network_close(guest, status)
            do i = 1, 5
                call network_close(many(i), status)
            end do
            call network_close(reads, status)
        end subroutine connect_many
    end subroutine slow_guests

    subroutine clean_end()
        !! Who has asked gets the answer, who rests goes at once.
        type(connection_t) :: rests, waits
        character(len=:), allocatable :: text
        integer(int64) :: start

        call hub_open(hub, site_answer, status, loops=2, workers=2)
        call connect(rests)
        call connect(waits)
        call network_send(waits, 'GET /slow HTTP/1.1'//NL//NL, status)
        call time_sleep(SECOND/10)
        start = time_steady()
        call hub_close(hub)
        call check(time_steady() - start < SECOND, 'it ends as soon as all is answered')
        call read_until(waits, '', text)
        call check(index(text, 'Connection: close') > 0 .and. index(text, 'at last') > 0, 'the answer still comes', text)
        call read_until(rests, '', text)
        call check(len(text) == 0, 'who rests is let go')
        call network_close(waits, status)
        call network_close(rests, status)
        call check(open_flows() == 0, 'every flow was closed')
    end subroutine clean_end

    subroutine covered()
        !! Through a cover, with a client that knows how it works.
        type(connection_t) :: guest
        character(len=:), allocatable :: text, masked, plain, part
        character(len=6) :: size
        integer :: n

        call hub_open(hub, site_answer, status, loops=1, workers=1, cover=new_mask)
        call connect(guest)
        call mask('GET /lines HTTP/1.1'//NL//'Connection: close'//NL//NL, masked)
        write (size, '(i6)') len(masked)
        call network_send(guest, 'HEL', status)
        call time_sleep(SECOND/50)
        call network_send(guest, 'LO'//size//masked(:10), status)
        call time_sleep(SECOND/50)
        call network_send(guest, masked(11:), status)
        call read_until(guest, '', text)
        call check(index(text, 'WELCOME') == 1, 'the greeting is answered')
        text = text(8:)
        plain = ''
        do while (len(text) >= 6)
            read (text(:6), *) n
            if (n == 0) exit
            call mask(text(7:6 + n), part)
            plain = plain//part
            text = text(7 + n:)
        end do
        call check(text == '     0', 'the end is told under the cover too', text)
        call check(index(plain, 'HTTP/1.1 200 OK') == 1 .and. index(plain, '100000'//new_line('a')) > 700000, &
            'the whole answer comes through the cover')
        call network_close(guest, status)
        call hub_close(hub)
    end subroutine covered

end module hub_cases

program test_hub
    use hub_cases
    implicit none

    call test_suite_init(suite, 'hub')
    call hub_open(hub, site_answer, status, loops=3, workers=8, early=site_early)
    call check(status%ok(), 'open')
    call simple()
    call kept_connection()
    call refusals()
    call workers()
    call streams('')
    call streams('-in-worker')
    call followers()
    call slow_guests()
    call clean_end()
    call covered()
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_hub
