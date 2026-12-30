module random_guests
    !! Requests in random pieces and with random damage, always the same ones.
    use, intrinsic :: iso_fortran_env, only: int64, int8
    use fortstd_network
    use fortstd_status, only: status_t
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_hub
    use fortweb_packing, only: accepts, pack_text
    use fortzip, only: gzip_decompress, zstd_decompress
    use hub_site
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=2), parameter :: NL = achar(13)//achar(10)
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(web_hub_t) :: hub
    integer(int64) :: seed = 20261230

contains

    integer function pick(n)
        !! From 1 to n.
        integer, intent(in) :: n

        seed = modulo(seed*48271_int64, 2147483647_int64)
        pick = 1 + int(modulo(seed/7, int(n, int64)))
    end function pick

    subroutine example(number, text)
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: text
        character(len=*), parameter :: HOST = 'Host: example'//NL, LAST = 'Connection: close'//NL//NL

        select case (number)
        case (1)
            text = 'GET /?name=a%20b&x=%zz HTTP/1.1'//NL//HOST//'Accept-Encoding: gzip;q=0.5, zstd'//NL//LAST
        case (2)
            text = 'POST /echo HTTP/1.1'//NL//HOST//'Content-Length: 26'//NL//LAST//'abcdefghijklmnopqrstuvwxyz'
        case (3)
            text = 'POST /echo HTTP/1.1'//NL//HOST//'Transfer-Encoding: chunked'//NL//LAST// &
                '5;x=y'//NL//'abcde'//NL//'10'//NL//'0123456789abcdef'//NL//'0'//NL//'More: 1'//NL//NL
        case (4)
            text = 'POST /upload HTTP/1.1'//NL//HOST//'Content-Length: 3000'//NL//LAST//repeat('xyz', 1000)
        case (5)
            text = 'GET / HTTP/1.1'//NL//HOST//NL//'POST /upload-in-worker HTTP/1.1'//NL//HOST// &
                'Transfer-Encoding: chunked'//NL//NL//'3'//NL//'abc'//NL//'0'//NL//NL// &
                'GET /header HTTP/1.1'//NL//HOST//'X-Question: 3'//NL//LAST
        case (6)
            text = 'GET /lines?size=known HTTP/1.1'//NL//HOST//LAST
        end select
    end subroutine example

    subroutine send_and_read(text, pieces, answer)
        character(len=*), intent(in) :: text
        integer, intent(in) :: pieces
        character(len=:), allocatable, intent(out) :: answer
        type(connection_t) :: guest
        character(len=:), allocatable :: part
        integer :: first, last, k

        call network_connect(guest, '127.0.0.1', hub%port, status, 5*SECOND)
        first = 1
        do k = 1, pieces
            last = first - 1 + pick(max(1, 2*len(text)/pieces))
            if (k == pieces .or. last > len(text)) last = len(text)
            ! a refusal may come before all is sent
            if (first <= last) call network_send(guest, text(first:last), status, 5*SECOND)
            first = last + 1
        end do
        call network_finish(guest, status)
        answer = ''
        do
            call network_receive(guest, part, status, 5*SECOND)
            if (.not. status%ok() .or. len(part) == 0) exit
            answer = answer//part
        end do
        call network_close(guest, status)
    end subroutine send_and_read

    subroutine without_dates(answer)
        character(len=:), allocatable, intent(inout) :: answer
        integer :: k

        do
            k = index(answer, 'Date: ')
            if (k == 0) return
            answer = answer(:k - 1)//answer(k + 37:)
        end do
    end subroutine without_dates

    subroutine pieces()
        !! However a request is cut, the answer is the same.
        character(len=:), allocatable :: text, whole, answer
        integer :: number, k, n_wrong

        do number = 1, 6
            call example(number, text)
            call send_and_read(text, 1, whole)
            call without_dates(whole)
            n_wrong = 0
            do k = 1, 60
                call send_and_read(text, 1 + pick(min(len(text), 40)), answer)
                call without_dates(answer)
                if (answer /= whole .or. len(answer) /= len(whole)) n_wrong = n_wrong + 1
            end do
            call test_assert(suite, index(whole, 'HTTP/1.1 2') == 1 .and. n_wrong == 0, 'cut into pieces: '//text(:20))
        end do
    end subroutine pieces

    subroutine damaged()
        !! The hub answers in its own words or not at all, and goes on.
        character(len=:), allocatable :: text, answer
        integer :: k, n_wrong, n_refused

        n_wrong = 0
        n_refused = 0
        do k = 1, 3000
            call example(pick(5), text)
            call damage(text)
            call send_and_read(text, pick(3), answer)
            if (len(answer) == 0) cycle
            if (index(answer, 'HTTP/1.1 ') /= 1) n_wrong = n_wrong + 1
            if (index(answer, 'HTTP/1.1 4') > 0) n_refused = n_refused + 1
        end do
        call test_assert(suite, n_wrong == 0, 'damaged requests get an answer or none')
        call test_assert(suite, n_refused > 300, 'many are refused')
        call send_and_read('GET / HTTP/1.1'//NL//'Host: x'//NL//'Connection: close'//NL//NL, 1, answer)
        call test_assert(suite, index(answer, 'HTTP/1.1 200') == 1, 'the hub goes on')
    end subroutine damaged

    subroutine damage(text)
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), parameter :: SIGNS = achar(0)//achar(9)//achar(10)//achar(13)//' :;,%/?=0123456789afAF-'//achar(255)
        integer :: k, place, other

        do k = 1, pick(4)
            if (len(text) < 2) return
            place = pick(len(text))
            other = pick(len(text))
            select case (pick(5))
            case (1)
                text(place:place) = SIGNS(pick(len(SIGNS)):)
            case (2)
                text = text(:place - 1)//text(place + 1:)
            case (3)
                text = text(:place)//text(min(place, other):)
            case (4)
                text = text(:place)//SIGNS(pick(len(SIGNS)):)//text(place + 1:)
            case (5)
                text(place:place) = achar(pick(256) - 1)
            end select
        end do
    end subroutine damage

    subroutine packing()
        character(len=:), allocatable :: text, packed, back
        character(len=*), parameter :: HEAD = 'GET /words HTTP/1.1'//NL//'Host: x'//NL//'Connection: close'//NL
        integer :: k

        call test_assert(suite, accepts('gzip, deflate, br, zstd', 'zstd'), 'zstd in a list')
        call test_assert(suite, .not. accepts('gzip;q=1.0, zstd;q=0.000', 'zstd'), 'zstd refused')
        call test_assert(suite, accepts('gzip;q=0.001, zstd;q=0', 'gzip'), 'little weight is enough')
        call test_assert(suite, .not. accepts('xgzip, gzipx', 'gzip') .and. .not. accepts('', 'gzip'), 'other names')
        call send_and_read(HEAD//NL, 1, text)
        call test_assert(suite, index(text, 'Content-Encoding') == 0 .and. index(text, 'Vary: Accept-Encoding') > 0, &
            'nothing is packed unasked')
        text = text(index(text, NL//NL) + 4:)
        do k = 1, 2
            call send_and_read(HEAD//'Accept-Encoding: '//merge('gzip     ', 'gzip,zstd', k == 1)//NL//NL, 1, packed)
            call test_assert(suite, index(packed, 'Content-Encoding: '//merge('gzip', 'zstd', k == 1)//NL) > 0, &
                'the kind of packing is told')
            call unpack(packed(index(packed, NL//NL) + 4:), k == 1, back)
            call test_assert(suite, back == text .and. len(back) == len(text) .and. len(packed) < len(text)/4, &
                'and it is smaller and the same')
        end do
        call send_and_read('GET /?name='//repeat('a', 2000)//' HTTP/1.1'//NL//'Host: x'//NL//'Accept-Encoding: gzip'//NL// &
            'Range: bytes=0-1'//NL//'Connection: close'//NL//NL, 1, packed)
        call test_assert(suite, index(packed, 'Content-Encoding: gzip') > 0, 'texts of any handler')
    end subroutine packing

    subroutine unpack(packed, is_gzip, text)
        character(len=*), intent(in), target :: packed
        logical, intent(in) :: is_gzip
        character(len=:), allocatable, intent(out) :: text
        integer(int8), allocatable :: bytes(:), plain(:)
        integer :: k, code

        allocate (bytes(len(packed)))
        do k = 1, len(packed)
            bytes(k) = transfer(packed(k:k), 0_int8)
        end do
        if (is_gzip) then
            call gzip_decompress(bytes, plain, code)
        else
            call zstd_decompress(bytes, plain, code)
        end if
        allocate (character(len=size(plain)) :: text)
        do k = 1, size(plain)
            text(k:k) = transfer(plain(k), 'a')
        end do
    end subroutine unpack

end module random_guests

program test_hub_random
    use random_guests

    call test_suite_init(suite, 'hub with random requests')
    call hub_open(hub, site_answer, status, loops=2, workers=2, early=site_early)
    call pieces()
    call damaged()
    call packing()
    call hub_close(hub)
    call test_assert(suite, open_flows() == 0, 'every stream was closed once')
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_hub_random
