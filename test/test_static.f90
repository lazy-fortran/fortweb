module static_cases
    !! Expected values are those of RFC 9110, sections 13 and 14.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network
    use fortstd_status, only: status_t
    use fortstd_system, only: file_write_all, folder_create, folder_create_temporary, folder_remove_tree
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_files, only: file_of_path
    use fortweb_hub
    use fortweb_static
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=2), parameter :: NL = achar(13)//achar(10)
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(web_hub_t) :: hub
    type(web_assets_t) :: assets
    character(len=:), allocatable :: folder, text

contains

    subroutine site(exchange)
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: name
        type(status_t) :: found

        if (index(exchange%path, '/disk/') == 1) then
            call file_of_path(folder, exchange%path(6:), name)
            call file_reply(exchange, name, found)
            if (.not. found%ok()) call exchange%reply(404, 'text/plain', 'no such file')
        else
            call assets_reply(assets, exchange)
        end if
    end subroutine site

    subroutine ask(path, lines, head, body, method)
        character(len=*), intent(in) :: path, lines
        character(len=:), allocatable, intent(out) :: head, body
        character(len=*), intent(in), optional :: method
        type(connection_t) :: guest
        character(len=:), allocatable :: part, first

        first = 'GET'
        if (present(method)) first = method
        call network_connect(guest, '127.0.0.1', hub%port, status, 5*SECOND)
        call network_send(guest, first//' '//path//' HTTP/1.1'//NL//'Host: x'//NL//lines//'Connection: close'//NL//NL, &
            status, 5*SECOND)
        head = ''
        do
            call network_receive(guest, part, status, 5*SECOND)
            if (.not. status%ok() .or. len(part) == 0) exit
            head = head//part
        end do
        call network_close(guest, status)
        body = head(index(head, NL//NL) + 4:)
        head = head(:index(head, NL//NL) + 1)
    end subroutine ask

    logical function same(a, b)
        character(len=*), intent(in) :: a, b

        same = a == b .and. len(a) == len(b)
    end function same

    subroutine value_of(head, name, value)
        character(len=*), intent(in) :: head, name
        character(len=:), allocatable, intent(out) :: value
        integer :: k

        k = index(head, NL//name//': ')
        value = ''
        if (k == 0) return
        value = head(k + len(name) + 4:)
        value = value(:index(value, NL) - 1)
    end subroutine value_of

    subroutine parts(path)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: head, body, tag
        character(len=20) :: size

        write (size, '(i0)') len(text)
        call ask(path, '', head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 200') == 1 .and. same(body, text), path//' as a whole')
        call value_of(head, 'ETag', tag)
        call test_assert(suite, len(tag) > 10 .and. index(head, NL//'Accept-Ranges: bytes'//NL) > 0, 'with a tag')
        call part('bytes=0-0', 1, 1, '0-0')
        call part('bytes=100-300099', 101, 300100, '100-300099')
        call part('bytes=-5', len(text) - 4, len(text), '')
        call part('bytes=5-', 6, len(text), '')
        call part('bytes=10-999999999999999999999999', 11, len(text), '')
        call part('bytes=-999999999999', 1, len(text), '')
        call whole('Range: bytes=5-4'//NL, 'last before first')
        call whole('Range: lines=1-2'//NL, 'other units')
        call whole('Range: bytes=0-1,4-5'//NL, 'several parts')
        call whole('Range: bytes=0-1'//NL//'If-Range: "other"'//NL, 'part of another version')
        call ask(path, 'Range: bytes=0-1'//NL//'If-Range: '//tag//NL, head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 206') == 1 .and. len(body) == 2, 'part of this version')
        call ask(path, 'Range: bytes='//trim(size)//'-'//NL, head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 416') == 1 .and. &
            index(head, 'Content-Range: bytes */'//trim(size)//NL) > 0, 'nothing behind the end')
        call ask(path, 'If-None-Match: "a", W/'//tag//NL, head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 304') == 1 .and. len(body) == 0, 'not sent again')
        call ask(path, 'Range: bytes=0-1'//NL, head, body, 'HEAD')
        call test_assert(suite, index(head, 'Content-Length: '//trim(size)//NL) > 0 .and. len(body) == 0, 'HEAD')
        call ask(path, 'Content-Length: 0'//NL, head, body, 'PUT')
        call test_assert(suite, index(head, 'HTTP/1.1 405') == 1 .and. index(head, 'Allow: GET, HEAD') > 0, 'only read')

    contains

        subroutine part(range, first, last, shown)
            character(len=*), intent(in) :: range, shown
            integer, intent(in) :: first, last

            call ask(path, 'Range: '//range//NL//'Accept-Encoding: gzip'//NL, head, body)
            call test_assert(suite, index(head, 'HTTP/1.1 206') == 1 .and. same(body, text(first:last)) .and. &
                index(head, 'Content-Range: bytes '//shown) > 0 .and. index(head, '/'//trim(size)//NL) > 0, range)
        end subroutine part

        subroutine whole(lines, what)
            character(len=*), intent(in) :: lines, what

            call ask(path, lines, head, body)
            call test_assert(suite, index(head, 'HTTP/1.1 200') == 1 .and. same(body, text), what)
        end subroutine whole
    end subroutine parts

    subroutine folder_of_assets()
        character(len=:), allocatable :: head, body, tag, plain_tag

        call ask('/static/sub/', '', head, body)
        call test_assert(suite, same(body, '<p>index</p>') .and. index(head, 'text/html') > 0, 'index of a folder')
        call ask('/static/.hidden', '', head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 404') == 1, 'hidden names stay hidden')
        call ask('/disk/../secret', '', head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 404') == 1, 'nothing outside')
        call ask('/disk/sub', '', head, body)
        call test_assert(suite, index(head, 'HTTP/1.1 404') == 1, 'a folder is no file')
        call ask('/disk/empty', '', head, body)
        call test_assert(suite, index(head, 'Content-Length: 0'//NL) > 0, 'an empty file')
        call ask('/static/words.txt', '', head, body)
        call value_of(head, 'ETag', plain_tag)
        call ask('/static/words.txt', 'Accept-Encoding: zstd, gzip'//NL, head, body)
        call value_of(head, 'ETag', tag)
        call test_assert(suite, index(head, 'Content-Encoding: zstd') > 0 .and. len(body) < len(text)/4 .and. &
            index(head, 'Vary: Accept-Encoding') > 0 .and. tag /= plain_tag, 'packed with a tag of its own')
        call ask('/static/words.txt', 'Accept-Encoding: gzip'//NL//'If-None-Match: '//tag//NL, head, body)
        call test_assert(suite, index(head, 'Content-Encoding: gzip') > 0 .and. index(head, '200') > 0, &
            'gzip is another version than zstd')
        call ask('/pageQ', '', head, body)
        call test_assert(suite, body == 'page' .and. index(head, 'Cache-Control: max-age=60') > 0, 'page of the program')
    end subroutine folder_of_assets

    subroutine prepare()
        integer :: k

        call folder_create_temporary('fortweb-', folder, status)
        call folder_create(folder//'/sub', status)
        allocate (character(len=700000) :: text)
        do k = 1, 100000
            write (text(7*k - 6:7*k), '(i6, a)') k, new_line('a')
        end do
        call file_write_all(folder//'/words.txt', text, status)
        call file_write_all(folder//'/empty', '', status)
        call file_write_all(folder//'/.hidden', 'x', status)
        call file_write_all(folder//'/sub/index.html', '<p>index</p>', status)
        call assets_load(assets, folder, status, '/static')
        do k = 1, 40
            call assets_add(assets, '/page'//achar(64 + modulo(7*k, 41)), 'page', cache='max-age=60')
        end do
        call test_assert(suite, status%ok(), 'folder loaded')
    end subroutine prepare

end module static_cases

program test_static
    use static_cases

    call test_suite_init(suite, 'static answers')
    call prepare()
    call hub_open(hub, site, status, loops=2, workers=2)
    call parts('/static/words.txt')
    call parts('/disk/words.txt')
    call folder_of_assets()
    call hub_close(hub)
    call folder_remove_tree(folder, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_static
