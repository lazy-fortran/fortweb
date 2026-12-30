module fortweb_static
    !! Answers that do not change from one request to the next: pages of a
    !! program from memory, and files of any size from the disk, both also in
    !! parts (RFC 9110, section 14) and with validators (section 13).
    use, intrinsic :: iso_c_binding, only: c_loc
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_close, file_info_t, file_open, file_read_all, file_read_into, file_t, folder_list, &
        file_info, KIND_FILE, KIND_FOLDER, OPEN_READ
    use fortweb_exchange, only: exchange_t, web_flow_t
    use fortweb_files, only: kind_of_file
    use fortweb_packing, only: accepts, pack_text
    implicit none
    private

    public :: assets_add, assets_load, assets_reply, file_reply, part_of_range

    integer(int64), parameter :: AT_ONCE = 262144
    integer, parameter :: PLAIN = 0, ZSTD = 1, GZIP = 2
    integer, parameter :: WHOLE = 0, PART = 1, NO_PART = 2

    type :: asset_t
        character(len=:), allocatable :: path, kind, cache
        character(len=64) :: hash = ''
        character(len=:), allocatable :: content, zstd, gzip
    end type asset_t

    type, public :: web_assets_t
        !! Filled before the hub opens and only read from then on, so that all
        !! threads send from the same memory.
        private
        integer :: n = 0
        type(asset_t), allocatable :: list(:)
        integer, allocatable :: order(:)        ! by path
    end type web_assets_t

    type, extends(web_flow_t) :: file_flow_t
        type(file_t) :: file
        integer(int64) :: next = 0, last = -1   ! bytes, counted from 0
    contains
        procedure :: give => file_give
        procedure :: close => file_flow_close
    end type file_flow_t

contains

    subroutine assets_add(assets, path, content, kind, cache)
        !! `path` begins with "/". Without `kind` the ending of the path tells
        !! it. `cache` is the value of Cache-Control: by default the client
        !! asks each time whether it still has the right one.
        type(web_assets_t), intent(inout) :: assets
        character(len=*), intent(in) :: path, content
        character(len=*), intent(in), optional :: kind, cache
        type(asset_t), allocatable :: grown(:)
        integer :: place, k
        logical :: is_there

        if (.not. allocated(assets%list)) allocate (assets%list(16), assets%order(0))
        call find(assets, path, place, is_there)
        if (is_there) then
            k = assets%order(place)
        else
            if (assets%n == size(assets%list)) then
                allocate (grown(2*assets%n))
                grown(:assets%n) = assets%list
                call move_alloc(grown, assets%list)
            end if
            assets%n = assets%n + 1
            k = assets%n
            assets%order = [assets%order(:place - 1), k, assets%order(place:)]
        end if
        associate (asset => assets%list(k))
            asset%path = path
            asset%content = content
            asset%hash = sha256_string(content)
            asset%cache = 'no-cache'
            if (present(cache)) asset%cache = cache
            if (present(kind)) then
                asset%kind = kind
            else
                call kind_of_file(path, asset%kind)
            end if
            call keep_smaller(content, 'zstd', 19, asset%zstd)
            call keep_smaller(content, 'gzip', 9, asset%gzip)
        end associate
    end subroutine assets_add

    subroutine keep_smaller(content, method, level, packed)
        character(len=*), intent(in) :: content, method
        integer, intent(in) :: level
        character(len=:), allocatable, intent(out) :: packed

        if (len(content) < 256) return
        call pack_text(content, method, packed, level)
        if (len(packed) > 0.95*len(content)) deallocate (packed)
    end subroutine keep_smaller

    pure subroutine find(assets, path, place, is_there)
        !! Its place in the order, or that where it belongs.
        type(web_assets_t), intent(in) :: assets
        character(len=*), intent(in) :: path
        integer, intent(out) :: place
        logical, intent(out) :: is_there
        integer :: last, middle

        place = 1
        last = assets%n
        do while (place <= last)
            middle = (place + last)/2
            if (llt(assets%list(assets%order(middle))%path, path)) then
                place = middle + 1
            else
                last = middle - 1
            end if
        end do
        is_there = .false.
        if (place > assets%n) return
        associate (found => assets%list(assets%order(place))%path)
            is_there = found == path .and. len(found) == len(path)
        end associate
    end subroutine find

    recursive subroutine assets_load(assets, folder, status, prefix, cache)
        !! All files below the folder, except those whose names begin with a
        !! point, with paths behind `prefix`, for example "/static".
        type(web_assets_t), intent(inout) :: assets
        character(len=*), intent(in) :: folder
        type(status_t), intent(out) :: status
        character(len=*), intent(in), optional :: prefix, cache
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        character(len=:), allocatable :: content, start
        integer :: k

        start = ''
        if (present(prefix)) start = prefix
        call folder_list(folder, names, kinds, status)
        if (.not. status%ok()) return
        do k = 1, names%n
            associate (name => names%items(k)%s)
                if (name(1:1) == '.') cycle
                if (kinds(k) == KIND_FOLDER) then
                    call assets_load(assets, folder//'/'//name, status, start//'/'//name, cache)
                else if (kinds(k) == KIND_FILE) then
                    call file_read_all(folder//'/'//name, content, status)
                    if (status%ok()) call assets_add(assets, start//'/'//name, content, cache=cache)
                end if
            end associate
            if (.not. status%ok()) return
        end do
    end subroutine assets_load

    subroutine assets_reply(assets, exchange, is_there)
        !! Sends from the memory of the assets. A path that ends with "/" means
        !! its index.html. Without `is_there` the answer is 404 for a path that
        !! nobody added, else that is left to the caller.
        type(web_assets_t), intent(in), target :: assets
        type(exchange_t), intent(inout) :: exchange
        logical, intent(out), optional :: is_there
        integer :: place
        logical :: found

        call find(assets, exchange%path, place, found)
        if (.not. found .and. exchange%path(len(exchange%path):) == '/') &
            call find(assets, exchange%path//'index.html', place, found)
        if (present(is_there)) is_there = found
        if (found) then
            call send_asset(assets%list(assets%order(place)), exchange)
        else if (.not. present(is_there)) then
            call exchange%reply(404, 'text/plain', 'not found')
        end if
    end subroutine assets_reply

    subroutine send_asset(asset, exchange)
        type(asset_t), intent(in), target :: asset
        type(exchange_t), intent(inout) :: exchange
        character(len=:), pointer :: text
        character(len=:), allocatable :: wanted
        integer(int64) :: first, last
        integer :: packing
        logical :: has_body, is_part

        if (.not. may_read(exchange)) return
        exchange%is_packable = .false.
        packing = PLAIN
        call exchange%header('Range', wanted, is_part)
        call exchange%header('Accept-Encoding', wanted)
        if (.not. is_part) then
            if (allocated(asset%gzip) .and. accepts(wanted, 'gzip')) packing = GZIP
            if (allocated(asset%zstd) .and. accepts(wanted, 'zstd')) packing = ZSTD
        end if
        call exchange%set('Content-Type', asset%kind)
        call exchange%set('Cache-Control', asset%cache)
        if (allocated(asset%gzip)) call exchange%set('Vary', 'Accept-Encoding')
        select case (packing)
        case (ZSTD)
            text => asset%zstd
            call exchange%set('Content-Encoding', 'zstd')
            call choose_part(exchange, '"'//asset%hash(:32)//'-z"', len(text, int64), first, last, has_body)
        case (GZIP)
            text => asset%gzip
            call exchange%set('Content-Encoding', 'gzip')
            call choose_part(exchange, '"'//asset%hash(:32)//'-g"', len(text, int64), first, last, has_body)
        case default
            text => asset%content
            call choose_part(exchange, '"'//asset%hash(:32)//'"', len(text, int64), first, last, has_body)
        end select
        if (has_body) exchange%shared => text(first + 1:last + 1)
    end subroutine send_asset

    logical function may_read(exchange)
        type(exchange_t), intent(inout) :: exchange

        may_read = exchange%asks('GET')
        if (may_read) return
        call exchange%set('Allow', 'GET, HEAD')
        exchange%status = 405
    end function may_read

    subroutine file_reply(exchange, name, status, kind, cache)
        !! A file from the disk, read by workers in pieces while it is sent.
        !! `name` is that of the file, so a path of a request has to go through
        !! `file_of_path`. With an error nothing is answered yet.
        type(exchange_t), intent(inout) :: exchange
        character(len=*), intent(in) :: name
        type(status_t), intent(out) :: status
        character(len=*), intent(in), optional :: kind, cache
        type(file_flow_t) :: flow
        type(file_info_t) :: info
        type(status_t) :: ignored
        character(len=:), allocatable :: own_kind
        character(len=40) :: tag
        logical :: has_body

        if (.not. may_read(exchange)) return
        call file_open(flow%file, name, OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(flow%file, info, status)
        if (status%ok() .and. info%kind /= KIND_FILE) then
            status%code = STD_ERR_NOT_FOUND
            status%message = name//' is no file'
        end if
        if (.not. status%ok()) then
            call file_close(flow%file, ignored)
            return
        end if
        if (present(kind)) then
            own_kind = kind
        else
            call kind_of_file(name, own_kind)
        end if
        call exchange%set('Content-Type', own_kind)
        own_kind = 'no-cache'
        if (present(cache)) own_kind = cache
        call exchange%set('Cache-Control', own_kind)
        write (tag, '(a, z0, "-", z0, a)') '"', info%size, info%modified, '"'
        call choose_part(exchange, trim(tag), info%size, flow%next, flow%last, has_body)
        if (.not. has_body .or. flow%last < flow%next) then
            call file_close(flow%file, ignored)
            return
        end if
        exchange%flow = flow
        exchange%flow_gives = .true.
        exchange%flow_size = flow%last - flow%next + 1
        exchange%in_worker = .true.
    end subroutine file_reply

    subroutine file_give(self, piece, is_last, has_failed)
        class(file_flow_t), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: piece
        logical, intent(out) :: is_last, has_failed
        character(len=:), allocatable, target :: text
        type(status_t) :: status
        integer(int64) :: n, got

        n = min(AT_ONCE, self%last - self%next + 1)
        allocate (character(len=n) :: text)
        call file_read_into(self%file, self%next, c_loc(text), n, got, status)
        has_failed = .not. status%ok() .or. got < n     ! somebody has cut the file
        self%next = self%next + n
        is_last = self%next > self%last
        call move_alloc(text, piece)
    end subroutine file_give

    subroutine file_flow_close(self)
        class(file_flow_t), intent(inout) :: self
        type(status_t) :: ignored

        call file_close(self%file, ignored)
    end subroutine file_flow_close

    ! conditions and parts

    subroutine choose_part(exchange, tag, size, first, last, has_body)
        !! What the client wants of `size` bytes: `first` to `last`, counted
        !! from 0, or nothing since it has them already.
        type(exchange_t), intent(inout) :: exchange
        character(len=*), intent(in) :: tag
        integer(int64), intent(in) :: size
        integer(int64), intent(out) :: first, last
        logical, intent(out) :: has_body
        character(len=:), allocatable :: value
        character(len=80) :: line
        integer :: outcome
        logical :: is_given

        first = 0
        last = size - 1
        has_body = .true.
        exchange%status = 200
        call exchange%set('ETag', tag)
        call exchange%header('If-None-Match', value)
        if (has_tag(value, tag)) then
            exchange%status = 304
            has_body = .false.
            return
        end if
        call exchange%set('Accept-Ranges', 'bytes')
        ! a part of another version would not fit to what the client has
        call exchange%header('If-Range', value, is_given)
        if (is_given .and. value /= tag) return
        call exchange%header('Range', value, is_given)
        if (.not. is_given .or. exchange%asks('HEAD')) return
        call part_of_range(value, size, first, last, outcome)
        if (outcome == NO_PART) then
            write (line, '("bytes */", i0)') size
            exchange%status = 416
            has_body = .false.
        else if (outcome == PART) then
            write (line, '("bytes ", i0, "-", i0, "/", i0)') first, last, size
            exchange%status = 206
        end if
        if (outcome /= WHOLE) call exchange%set('Content-Range', trim(line))
    end subroutine choose_part

    pure logical function has_tag(list, tag)
        !! In If-None-Match, where weak and strong tags are the same.
        character(len=*), intent(in) :: list, tag

        has_tag = list == '*' .or. index(list, tag) > 0
    end function has_tag

    pure subroutine part_of_range(range, size, first, last, outcome)
        !! For "bytes=0-99", "bytes=100-" and "bytes=-100". Everything else,
        !! also several parts at once, gets the whole, as the standard allows.
        character(len=*), intent(in) :: range
        integer(int64), intent(in) :: size
        integer(int64), intent(out) :: first, last
        integer, intent(out) :: outcome
        integer(int64) :: from, to
        integer :: minus

        first = 0
        last = size - 1
        outcome = WHOLE
        if (index(range, 'bytes=') /= 1) return
        associate (part_text => range(7:))
            minus = index(part_text, '-')
            if (minus == 0 .or. len_trim(part_text) < 2) return
            from = number(part_text(:minus - 1))
            to = number(trim(part_text(minus + 1:)))
            if (from == -2 .or. to == -2) return
        end associate
        if (from == -1) then
            from = max(0_int64, size - to)
            if (to == 0) from = size
            to = size - 1
        else
            if (to == -1) to = size - 1
            if (to < from .and. from < size) return
            to = min(to, size - 1)
        end if
        outcome = NO_PART
        if (from >= size) return
        outcome = PART
        first = from
        last = to
    end subroutine part_of_range

    pure integer(int64) function number(text)
        !! -1 for an empty text and -2 for one that is no number. A number that
        !! is too large is as good as the largest one.
        character(len=*), intent(in) :: text
        integer :: k

        number = -2
        if (verify(text, '0123456789') > 0) return
        number = -1
        if (len(text) == 0) return
        number = 0
        do k = 1, len(text)
            number = min(number, 10_int64**17)*10 + iachar(text(k:k)) - iachar('0')
        end do
    end function number

end module fortweb_static
