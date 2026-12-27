program test_url
    !! URLs after RFC 3986, and the paths of files that a request may have.
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortweb_files, only: content_type, file_of_path
    use fortweb_url
    implicit none

    type(test_suite_t) :: suite

    call test_suite_init(suite, 'fortweb_url')
    call parts()
    call codes()
    call files()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine expect(text, scheme, host, port, target)
        character(len=*), intent(in) :: text, scheme, host, target
        integer, intent(in) :: port
        type(url_t) :: url
        type(status_t) :: status
        call url_parse(text, url, status)
        call check(status%ok(), text)
        if (.not. status%ok()) return
        call check(url%scheme == scheme .and. url%port == port, 'scheme and port of '//text)
        call test_assert_equal_str(suite, host, url%host, 'host of '//text)
        call test_assert_equal_str(suite, target, url%target, 'target of '//text)
    end subroutine expect

    subroutine refuse(text)
        character(len=*), intent(in) :: text
        type(url_t) :: url
        type(status_t) :: status
        call url_parse(text, url, status)
        call check(.not. status%ok(), 'refused: '//text)
    end subroutine refuse

    subroutine parts()
        character(len=:), allocatable :: text
        call expect('http://example.org:8080/api/log?from=3', 'http', 'example.org', 8080, '/api/log?from=3')
        call expect('HTTPS://example.org', 'https', 'example.org', 443, '/')
        call expect('http://[::1]:4190/x', 'http', '::1', 4190, '/x')
        call expect('http://[::1]', 'http', '::1', 80, '/')
        call expect('http://a?b=c:d', 'http', 'a', 80, '/?b=c:d')
        call expect('http://a/b#c', 'http', 'a', 80, '/b')
        call expect('ipp://printer/ipp/print', 'ipp', 'printer', 0, '/ipp/print')
        call refuse('/relative')
        call refuse('http://')
        call refuse('http:///x')
        call refuse('http://a:0/')
        call refuse('http://a:65536/')
        call refuse('http://a:8x/')
        call refuse('http://::1/')
        call refuse('http://[::1/')
        call refuse('http://name:word@a/')
        call refuse('http://a/ HTTP/1.1')
        call refuse('http://a/'//achar(13)//achar(10)//'X: y')
        call url_host('::1', 81, text)
        call test_assert_equal_str(suite, '[::1]:81', text, 'an address with a port')
        call url_host('a', 80, text)
        call test_assert_equal_str(suite, 'a', text, 'the usual port')
        call url_host('a', 80, text, usual=443)
        call test_assert_equal_str(suite, 'a:80', text, 'a port that is not the usual one')
    end subroutine parts

    subroutine codes()
        character(len=:), allocatable :: text, back, all
        integer :: i
        call url_encode('a b+c/ü', text)
        call test_assert_equal_str(suite, 'a%20b%2Bc%2F%C3%BC', text, 'encoded')
        allocate (character(len=256) :: all)
        do i = 0, 255
            all(i + 1:i + 1) = achar(i)
        end do
        call url_encode(all, text)
        call url_decode(text, back)
        call check(back == all, 'all bytes come back')
        call url_decode('100%zz+1%2', text)
        call test_assert_equal_str(suite, '100%zz+1%2', text, 'what is no code stays')
        call test_assert_equal_str(suite, '/a%20b', target_path('/a%20b?c=d'), 'path of a target')
        call test_assert_equal_str(suite, 'src/a b.f90', target_value('/x?ref=main&path=src%2Fa+b.f90&x', 'path'), &
            'a value')
        call test_assert_equal_str(suite, '', target_value('/x?ref=main', 'path'), 'no such value')
        call test_assert_equal_str(suite, '', target_value('/x', 'path'), 'no query')
        call test_assert_equal_str(suite, '', target_value('/path=1', 'path'), 'a path is no query')
    end subroutine codes

    subroutine files()
        call file('/', '/srv/w/index.html')
        call file('/present/deck/p01.svg', '/srv/w/present/deck/p01.svg')
        call file('/a/', '/srv/w/a/index.html')
        call file('/a+b%20c.txt', '/srv/w/a+b c.txt')
        call file('/a/../../etc/passwd', '')
        call file('/a/%2e%2e/b', '')
        call file('/a%2f..%2fb', '')
        call file('/.git/config', '')
        call file('/a%00b', '')
        call file('/a\b', '')
        call file('/a%5c..%5cb', '')
        call file('/C:/x', '')
        call file('//etc/passwd', '')
        call file('index.html', '')
        call file('', '')
        call check(content_type('a/b.wasm') == 'application/wasm', 'type of wasm')
        call check(content_type('a/b.mjs') == 'text/javascript; charset=utf-8', 'type of a module')
        call check(content_type('a.b/c') == 'application/octet-stream', 'a point in the folder only')
    end subroutine files

    subroutine file(path, expected)
        character(len=*), intent(in) :: path, expected
        character(len=:), allocatable :: name
        call file_of_path('/srv/w', path, name)
        call test_assert_equal_str(suite, expected, name, 'file of '//path)
    end subroutine file

end program test_url
