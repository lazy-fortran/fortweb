module fortweb_url
    !! The parts of a URL, and what a server reads from the target of a request.
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT
    use fortstd_string, only: to_lower
    implicit none
    private

    public :: url_parse, url_host, url_encode, url_decode, target_path, target_value

    type, public :: url_t
        character(len=:), allocatable :: scheme     ! in small letters
        character(len=:), allocatable :: host       ! without the brackets of an address such as ::1
        character(len=:), allocatable :: target     ! path and query, at least "/"
        integer :: port = 0
    end type url_t

    character(len=*), parameter :: DIGITS = '0123456789', HEX = '0123456789ABCDEF'
    character(len=*), parameter :: PLAIN = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'//DIGITS//'-._~'

contains

    subroutine url_parse(text, url, status)
        !! http and https have their usual port. For another scheme the port is
        !! 0 if there is none in the text.
        character(len=*), intent(in) :: text
        type(url_t), intent(out) :: url
        type(status_t), intent(out) :: status
        integer :: first, last, finish, colon, i

        status = status_fail(STD_ERR_ARGUMENT, 'not a URL: '//text)
        first = index(text, '://') + 3
        if (first < 5) return
        do i = 1, len(text)
            if (iachar(text(i:i)) <= 32 .or. iachar(text(i:i)) == 127) return
        end do
        url%scheme = to_lower(text(:first - 4))
        if (url%scheme == 'http') url%port = 80
        if (url%scheme == 'https') url%port = 443
        finish = index(text, '#') - 1
        if (finish < 0) finish = len(text)
        last = first + scan(text(first:finish), '/?') - 2
        if (last < first - 1) last = finish
        url%target = text(last + 1:finish)
        if (len(url%target) == 0) url%target = '/'
        if (url%target(1:1) == '?') url%target = '/'//url%target
        ! a name with a password does not belong in a URL
        if (last < first .or. index(text(first:last), '@') > 0) return
        colon = first - 1 + index(text(first:last), ':', back=.true.)
        if (colon >= first .and. index(text(colon + 1:last), ']') == 0) then
            url%port = number(text(colon + 1:last))
            if (url%port < 1 .or. url%port > 65535) return
            last = colon - 1
        end if
        if (last < first) return
        if (text(first:first) == '[') then
            if (text(last:last) /= ']' .or. last < first + 2) return
            first = first + 1
            last = last - 1
        else if (index(text(first:last), ':') > 0) then
            return
        end if
        url%host = text(first:last)
        status = status_t()
    end subroutine url_parse

    subroutine url_host(host, port, text, usual)
        !! As it stands in a URL and in the header line `Host`, without the
        !! port if that is the usual one, by default 80.
        character(len=*), intent(in) :: host
        integer, intent(in) :: port
        character(len=:), allocatable, intent(out) :: text
        integer, intent(in), optional :: usual
        character(len=12) :: port_text
        integer :: without

        text = host
        if (index(host, ':') > 0) text = '['//host//']'
        without = 80
        if (present(usual)) without = usual
        if (port == without) return
        write (port_text, '(i0)') port
        text = text//':'//trim(port_text)
    end subroutine url_host

    subroutine url_encode(text, encoded)
        !! For a value in a query or a name in a path: everything but letters,
        !! digits and -._~ as % and two digits.
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: encoded
        character(len=3*len(text)) :: buffer
        integer :: i, n, b

        n = 0
        do i = 1, len(text)
            if (index(PLAIN, text(i:i)) > 0) then
                n = n + 1
                buffer(n:n) = text(i:i)
            else
                b = iachar(text(i:i))
                buffer(n + 1:n + 3) = '%'//HEX(b/16 + 1:b/16 + 1)//HEX(mod(b, 16) + 1:mod(b, 16) + 1)
                n = n + 3
            end if
        end do
        encoded = buffer(:n)
    end subroutine url_encode

    pure subroutine url_decode(encoded, text, plus_is_blank)
        !! What is not % and two digits stays as it is. In a query, but not in a
        !! path, + stands for a blank.
        character(len=*), intent(in) :: encoded
        character(len=:), allocatable, intent(out) :: text
        logical, intent(in), optional :: plus_is_blank
        character(len=len(encoded)) :: buffer
        logical :: blank
        integer :: i, n, high, low

        blank = .false.
        if (present(plus_is_blank)) blank = plus_is_blank
        i = 1
        n = 0
        do while (i <= len(encoded))
            n = n + 1
            buffer(n:n) = encoded(i:i)
            if (blank .and. encoded(i:i) == '+') buffer(n:n) = ' '
            if (encoded(i:i) == '%' .and. i + 2 <= len(encoded)) then
                high = scan('0123456789abcdef', to_lower(encoded(i + 1:i + 1))) - 1
                low = scan('0123456789abcdef', to_lower(encoded(i + 2:i + 2))) - 1
                if (high >= 0 .and. low >= 0) then
                    buffer(n:n) = achar(16*high + low)
                    i = i + 2
                end if
            end if
            i = i + 1
        end do
        text = buffer(:n)
    end subroutine url_decode

    pure function target_path(target) result(path)
        !! Without the query, not decoded.
        character(len=*), intent(in) :: target
        character(len=index(target//'?', '?') - 1) :: path

        path = target
    end function target_path

    pure integer function value_length(target, key) result(n)
        character(len=*), intent(in) :: target, key
        character(len=:), allocatable :: whole

        call find_value(target, key, whole)
        n = len(whole)
    end function value_length

    function target_value(target, key) result(value)
        !! What the query has for `key`, decoded. Empty if it has nothing.
        character(len=*), intent(in) :: target, key
        character(len=value_length(target, key)) :: value
        character(len=:), allocatable :: whole

        call find_value(target, key, whole)
        value = whole
    end function target_value

    pure subroutine find_value(target, key, value)
        !! What the query has for `key`, decoded. Empty if it has nothing.
        character(len=*), intent(in) :: target, key
        character(len=:), allocatable, intent(out) :: value
        character(len=:), allocatable :: name
        integer :: first, last, equals

        value = ''
        first = index(target, '?') + 1
        if (first == 1) return
        do while (first <= len(target))
            last = first + index(target(first:), '&') - 2
            if (last < first - 1) last = len(target)
            equals = first - 1 + index(target(first:last), '=')
            if (equals >= first) then
                call url_decode(target(first:equals - 1), name, plus_is_blank=.true.)
                if (name == key .and. len(name) == len(key)) then
                    call url_decode(target(equals + 1:last), value, plus_is_blank=.true.)
                    return
                end if
            end if
            first = last + 2
        end do
    end subroutine find_value

    pure integer function number(text)
        !! -1 for anything but one to five digits.
        character(len=*), intent(in) :: text
        integer :: i

        number = -1
        if (len(text) < 1 .or. len(text) > 5 .or. verify(text, DIGITS) > 0) return
        number = 0
        do i = 1, len(text)
            number = 10*number + index(DIGITS, text(i:i)) - 1
        end do
    end function number

end module fortweb_url
