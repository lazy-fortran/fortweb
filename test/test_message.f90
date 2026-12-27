program test_message
    !! Messages after RFC 9112, whole, in single bytes and several at once.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortweb_message
    implicit none

    character(len=2), parameter :: NL = achar(13)//achar(10)
    character(len=*), parameter :: GET = 'GET /value/a?b=c HTTP/1.1'//NL//'Host: a'//NL//NL
    character(len=*), parameter :: POST = 'POST /claim HTTP/1.1'//NL//'Host: a'//NL// &
        'CONTENT-length:  11 '//NL//NL//'line 1'//achar(10)//achar(0)//NL//' '
    ! 4, 5 and 14 bytes, with an extension and a trailer
    character(len=*), parameter :: CHUNKED = 'POST /x HTTP/1.1'//NL//'Transfer-Encoding: Chunked'//NL//NL// &
        '4'//NL//'Wiki'//NL//'5;name=value'//NL//'pedia'//NL//'E'//NL//' in'//NL//NL//'chunks.'//NL// &
        '0'//NL//'Expires: never'//NL//NL
    type(test_suite_t) :: suite

    call test_suite_init(suite, 'fortweb_message')
    call requests()
    call pieces()
    call answers()
    call parts()
    call refusals()
    call limits()
    call writing()
    call long_body()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine requests()
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        integer :: state
        call parser%add(GET//POST//CHUNKED//'GET /last HTTP/1.0'//NL//NL)
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%method == 'GET', 'first request')
        call test_assert_equal_str(suite, '/value/a?b=c', message%target, 'its target')
        call check(len(message%body) == 0 .and. .not. message%is_last, 'no body, the connection stays')
        call test_assert_equal_str(suite, 'a', message%header('host'), 'its host')
        call test_assert_equal_str(suite, '', message%header('accept'), 'a header that is not there')
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%method == 'POST', 'second request')
        call test_assert_equal_str(suite, 'line 1'//achar(10)//achar(0)//NL//' ', message%body, 'a body of any bytes')
        call parser%next(message, state)
        call test_assert_equal_str(suite, 'Wikipedia in'//NL//NL//'chunks.', message%body, 'a body in chunks')
        call parser%next(message, state)
        call check(message%target == '/last' .and. message%is_last, 'HTTP/1.0 ends the connection')
        call parser%next(message, state)
        call check(state == PARSER_NEEDS_MORE, 'nothing is left')
    end subroutine requests

    subroutine pieces()
        !! Cut at every place, and byte by byte.
        character(len=*), parameter :: ALL = CHUNKED//POST//GET
        type(http_parser_t) :: parser
        integer :: i, n, wrong
        character(len=:), allocatable :: bodies
        wrong = 0
        do i = 0, len(ALL)
            parser = http_parser_t()
            bodies = ''
            n = 0
            call parser%add(ALL(:i))
            call take(parser, bodies, n)
            call parser%add(ALL(i + 1:))
            call take(parser, bodies, n)
            if (n /= 3 .or. bodies /= 'Wikipedia in'//NL//NL//'chunks.|line 1'//achar(10)//achar(0)//NL//' ||') &
                wrong = wrong + 1
        end do
        call check(wrong == 0, 'the same messages from any two pieces')
        parser = http_parser_t()
        bodies = ''
        n = 0
        do i = 1, len(ALL)
            call parser%add(ALL(i:i))
            call take(parser, bodies, n)
        end do
        call check(n == 3 .and. bodies == 'Wikipedia in'//NL//NL//'chunks.|line 1'//achar(10)//achar(0)//NL//' ||', &
            'the same messages from single bytes')
    end subroutine pieces

    subroutine take(parser, bodies, n)
        type(http_parser_t), intent(inout) :: parser
        character(len=:), allocatable, intent(inout) :: bodies
        integer, intent(inout) :: n
        type(http_message_t) :: message
        integer :: state
        do
            call parser%next(message, state)
            if (state /= PARSER_HAS_MESSAGE) exit
            n = n + 1
            bodies = bodies//message%body//'|'
        end do
    end subroutine take

    subroutine answers()
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        integer :: state
        parser%answers = .true.
        call parser%add('HTTP/1.1 100 Continue'//NL//NL//'HTTP/1.1 200 OK'//NL//'Content-Length: 3'//NL//NL//'abc')
        call parser%next(message, state)
        call check(message%status == 200 .and. message%body == 'abc', '"go on" is not the answer')
        parser%without_body = .true.
        call parser%add('HTTP/1.1 200'//NL//'Content-Length: 3'//NL//NL//'HTTP/1.1 304 Not Modified'//NL// &
            'Content-Length: 9'//NL//NL//'HTTP/1.0 404 Not Found'//NL//NL//'no')
        call parser%next(message, state)
        call check(message%status == 200 .and. len(message%body) == 0, 'the answer to HEAD')
        call parser%next(message, state)
        call check(message%status == 304 .and. len(message%body) == 0, 'an answer that never has a body')
        call parser%next(message, state)
        call check(state == PARSER_NEEDS_MORE, 'an answer without a size goes on')
        call parser%add('thing')
        call parser%finish(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%body == 'nothing' .and. message%is_last, &
            'up to the end of the connection')
        call parser%finish(message, state)
        call check(state == PARSER_NEEDS_MORE, 'an end between two messages')
        call parser%add('HTTP/1.1 200 OK'//NL//'Content-Length: 30'//NL//NL//'cut')
        call parser%finish(message, state)
        call check(state == PARSER_REFUSES, 'an answer that is cut')
    end subroutine answers

    subroutine refused(text, status, what)
        character(len=*), intent(in) :: text, what
        integer, intent(in) :: status
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        integer :: state
        parser%most_body = 1000
        call parser%add(text)
        call parser%next(message, state)
        call check(state == PARSER_REFUSES .and. parser%status == status, 'refused: '//what)
    end subroutine refused

    subroutine refusals()
        character(len=*), parameter :: LINE = 'POST / HTTP/1.1'//NL
        call refused(LINE//'Content-Length: 3'//NL//'Transfer-Encoding: chunked'//NL//NL, 400, 'two ways to end a body')
        call refused(LINE//'Content-Length: 3'//NL//'Content-Length: 4'//NL//NL, 400, 'two sizes')
        call refused(LINE//'Content-Length: +3'//NL//NL, 400, 'a sign')
        call refused(LINE//'Content-Length: 18446744073709551617'//NL//NL, 400, 'a size that wraps around')
        call refused(LINE//'Content-Length: 1001'//NL//NL, 413, 'a body that is too long')
        call refused(LINE//'Transfer-Encoding: gzip, chunked'//NL//NL, 501, 'an unknown coding')
        call refused(LINE//'Content-Length : 3'//NL//NL, 400, 'a blank before the colon')
        call refused(LINE//'A: b'//NL//' c'//NL//NL, 400, 'a continued line')
        call refused(LINE//'A: b'//achar(10)//'C: d'//NL//NL, 400, 'a line feed alone')
        call refused(LINE//'no colon'//NL//NL, 400, 'a line without a colon')
        call refused('GET  / HTTP/1.1'//NL//NL, 400, 'two blanks')
        call refused('GET / HTTP/2.0'//NL//NL, 505, 'another version')
        call refused('GET'//NL//NL, 400, 'no target')
        call refused(LINE//'Transfer-Encoding: chunked'//NL//NL//'3e9'//NL//repeat('x', 1001), 413, 'long chunks')
        call refused(LINE//'Transfer-Encoding: chunked'//NL//NL//'x'//NL, 400, 'a chunk without a size')
        call refused(LINE//'Transfer-Encoding: chunked'//NL//NL//'fffffffffffffffff'//NL, 400, 'a huge chunk')
        call refused(LINE//'Transfer-Encoding: chunked'//NL//NL//'1'//NL//'abc', 400, 'a chunk that is longer than it says')
        call refused(LINE//'Transfer-Encoding: chunked'//NL//NL//'0'//NL//repeat('x', 9000), 400, 'an endless trailer')
        call refused('GET / HTTP/1.1'//NL//'A: '//repeat('x', 70000), 431, 'an endless head')
    end subroutine refusals

    subroutine limits()
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        integer :: state
        parser%most_body = 1000
        call parser%add('PUT / HTTP/1.1'//NL//'Expect: 100-continue'//NL//'Content-Length: 1000'//NL//NL)
        call parser%next(message, state)
        call check(state == PARSER_NEEDS_MORE .and. parser%wants_continue, 'a client that waits')
        call parser%add(repeat('x', 1000))
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. len(message%body) == 1000, 'the longest body')
        call check(.not. parser%wants_continue, 'it does not wait any more')
        call parser%add('PUT / HTTP/1.1'//NL//'Transfer-Encoding: chunked'//NL//NL// &
            '3e7'//NL//repeat('y', 999)//NL//'1'//NL//'y'//NL//'0'//NL//NL)
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%body == repeat('y', 1000), 'the longest body in chunks')
    end subroutine limits

    subroutine parts()
        !! An answer that is used before it is complete.
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        character(len=:), allocatable :: text
        integer :: state, status
        parser%answers = .true.
        call parser%add('HTTP/1.1 200 OK'//NL//'Transfer-Encoding: chun')
        call parser%next(message, state)
        call parser%take(status, text)
        call check(status == 0 .and. len(text) == 0, 'half a head')
        call parser%add('ked'//NL//NL//'3'//NL//'abc'//NL//'4'//NL//'de')
        call parser%next(message, state)
        call parser%take(status, text)
        call check(state == PARSER_NEEDS_MORE .and. status == 200 .and. text == 'abcde', 'the first part')
        call parser%take(status, text)
        call check(status == 200 .and. len(text) == 0, 'nothing new')
        call parser%add('fg'//NL//'0'//NL//NL)
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%body == 'fg', 'the end has only the last part')
        call parser%add('HTTP/1.1 200 OK'//NL//'Content-Length: 5'//NL//NL//'abc')
        call parser%next(message, state)
        call parser%take(status, text)
        call check(text == 'abc', 'a part of an answer with a size')
        call parser%add('de')
        call parser%next(message, state)
        call check(state == PARSER_HAS_MESSAGE .and. message%body == 'de', 'its last part')
    end subroutine parts

    subroutine writing()
        type(http_message_t) :: message
        character(len=:), allocatable :: text
        message%method = 'POST'
        message%target = '/claim'
        message%body = 'abc'
        call message%set('Fx-Number', '1')
        call message%set('X', 'a'//NL//'Evil: b')
        call request_text(message, 'here:80', text)
        call test_assert_equal_str(suite, 'POST /claim HTTP/1.1'//NL//'Host: here:80'//NL//'Fx-Number: 1'//NL// &
            'X: a'//NL//'Content-Length: 3'//NL//NL//'abc', text, 'a request')
        message = http_message_t()
        message%status = 200
        message%body = 'abc'
        message%is_last = .true.
        call answer_text(message, text)
        call test_assert_equal_str(suite, 'HTTP/1.1 200 OK'//NL//'Connection: close'//NL//'Content-Length: 3'//NL//NL// &
            'abc', text, 'an answer')
        call answer_text(message, text, without_body=.true.)
        call test_assert_equal_str(suite, 'HTTP/1.1 200 OK'//NL//'Connection: close'//NL//'Content-Length: 3'//NL//NL, &
            text, 'an answer to HEAD')
        message = http_message_t()
        message%status = 304
        call answer_text(message, text)
        call test_assert_equal_str(suite, 'HTTP/1.1 304 Not Modified'//NL//NL, text, 'an answer without a size')
        message%status = 404
        call answer_text(message, text)
        call test_assert_equal_str(suite, 'HTTP/1.1 404 Not Found'//NL//'Content-Length: 0'//NL//NL, text, 'an empty answer')
    end subroutine writing

    subroutine long_body()
        !! The time grows with the size and not with its square.
        integer, parameter :: PIECE = 65536, N = 1600
        type(http_parser_t) :: parser
        type(http_message_t) :: message
        character(len=PIECE) :: text
        integer(int64) :: start, finish, rate
        integer :: i, state
        parser%most_body = 2_int64**31
        do i = 1, PIECE
            text(i:i) = achar(modulo(i, 251))
        end do
        call system_clock(start, rate)
        call parser%add('PUT / HTTP/1.1'//NL//'Transfer-Encoding: chunked'//NL//NL)
        do i = 1, N
            call parser%add('10000'//NL//text//NL)
            call parser%next(message, state)
        end do
        call parser%add('0'//NL//NL)
        call parser%next(message, state)
        call system_clock(finish)
        call check(state == PARSER_HAS_MESSAGE .and. len(message%body) == N*PIECE, '100 MB in chunks')
        call check(message%body((N - 1)*PIECE + 1:) == text, 'its last part')
        call check(finish - start < 10*rate, 'within ten seconds')
    end subroutine long_body

end program test_message
