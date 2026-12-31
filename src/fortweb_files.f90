module fortweb_files
    !! Answers from files below a folder, with content types and validators.
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_system, only: file_read_all
    use fortweb_message, only: http_message_t
    use fortweb_url, only: target_path, url_decode
    implicit none
    private

    public :: content_type, file_answer, file_of_path, kind_of_file

contains

    subroutine file_answer(request, root, answer, cache)
        !! To GET and HEAD for a file below `root`. The validator is the hash of
        !! the content, so a file that the client has already costs one short
        !! answer. `cache` is the value of Cache-Control: by default the client
        !! asks each time.
        type(http_message_t), intent(in) :: request
        character(len=*), intent(in) :: root
        type(http_message_t), intent(out) :: answer
        character(len=*), intent(in), optional :: cache
        character(len=:), allocatable :: path, tag
        type(status_t) :: status

        if (request%method /= 'GET' .and. request%method /= 'HEAD') then
            answer%status = 405
            call answer%set('Allow', 'GET, HEAD')
            return
        end if
        answer%status = 404
        call file_of_path(root, target_path(request%target), path)
        if (len(path) == 0) return
        call file_read_all(path, answer%body, status)
        if (.not. status%ok()) return
        tag = '"'//sha256_string(answer%body)//'"'
        answer%status = 200
        if (request%header('if-none-match') == tag) then
            answer%status = 304
            deallocate (answer%body)
        else
            call answer%set('Content-Type', content_type(path))
        end if
        call answer%set('ETag', tag)
        if (present(cache)) then
            call answer%set('Cache-Control', cache)
        else
            call answer%set('Cache-Control', 'no-cache')
        end if
    end subroutine file_answer

    subroutine file_of_path(root, path, file)
        !! With index.html for a folder. Empty for names that begin with a
        !! point, empty names, backslashes, colons and control characters, so
        !! that no request leaves `root` on any system.
        character(len=*), intent(in) :: root, path
        character(len=:), allocatable, intent(out) :: file
        character(len=:), allocatable :: name
        integer :: i

        file = ''
        call url_decode(path, name)
        if (index(name, '/') /= 1 .or. index(name, '//') > 0 .or. index(name, '/.') > 0) return
        if (scan(name, '\:') > 0) return
        do i = 1, len(name)
            if (iachar(name(i:i)) < 32 .or. iachar(name(i:i)) == 127) return
        end do
        file = root//name
        if (name(len(name):) == '/') file = file//'index.html'
    end subroutine file_of_path

    pure integer function kind_length(path) result(n)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: kind

        call kind_of_file(path, kind)
        n = len(kind)
    end function kind_length

    pure function content_type(path) result(kind)
        character(len=*), intent(in) :: path
        character(len=kind_length(path)) :: kind
        character(len=:), allocatable :: whole

        call kind_of_file(path, whole)
        kind = whole
    end function content_type

    pure subroutine kind_of_file(path, kind)
        !! The Content-Type by the ending of the name.
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: kind
        integer :: dot

        kind = 'application/octet-stream'
        dot = index(path, '.', back=.true.)
        if (dot == 0 .or. dot < index(path, '/', back=.true.)) return
        select case (path(dot + 1:))
        case ('html'); kind = 'text/html; charset=utf-8'
        case ('js', 'mjs'); kind = 'text/javascript; charset=utf-8'
        case ('css'); kind = 'text/css; charset=utf-8'
        case ('txt'); kind = 'text/plain; charset=utf-8'
        case ('json', 'map'); kind = 'application/json'
        case ('webmanifest'); kind = 'application/manifest+json'
        case ('wasm'); kind = 'application/wasm'
        case ('pdf'); kind = 'application/pdf'
        case ('svg'); kind = 'image/svg+xml'
        case ('png'); kind = 'image/png'
        case ('jpg', 'jpeg'); kind = 'image/jpeg'
        case ('webp'); kind = 'image/webp'
        case ('mp4'); kind = 'video/mp4'
        case ('woff2'); kind = 'font/woff2'
        end select
    end subroutine kind_of_file

end module fortweb_files
