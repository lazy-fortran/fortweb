module fortweb_packing
    !! Compression of answers for clients that accept it.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc
    use, intrinsic :: iso_fortran_env, only: int8, int64
    use fortweb_exchange, only: exchange_t
    use fortweb_head, only: same_word
    use fortzip, only: gzip_compress, zstd_compress
    implicit none
    private

    public :: pack_answer, pack_text, accepts

    integer, parameter :: LEAST = 1024          ! bytes, a shorter answer fits into one packet anyway

contains

    subroutine pack_answer(exchange)
        !! Not for an answer that has a secret next to what a stranger chose:
        !! its size tells about the secret. Set `is_packable` to .false. there.
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: wanted, packed, method

        if (.not. exchange%is_text .or. .not. exchange%is_packable) return
        if (.not. allocated(exchange%content)) return
        if (len(exchange%content) < LEAST .or. exchange%status == 206) return
        call exchange%set('Vary', 'Accept-Encoding')
        call exchange%header('Accept-Encoding', wanted)
        if (accepts(wanted, 'zstd')) then
            method = 'zstd'
        else if (accepts(wanted, 'gzip')) then
            method = 'gzip'
        else
            return
        end if
        call pack_text(exchange%content, method, packed)
        if (len(packed) >= len(exchange%content)) return
        call move_alloc(packed, exchange%content)
        call exchange%set('Content-Encoding', method)
    end subroutine pack_answer

    subroutine pack_text(text, method, packed, level)
        character(len=*), intent(in), target :: text
        character(len=*), intent(in) :: method
        character(len=:), allocatable, intent(out), target :: packed
        integer, intent(in), optional :: level
        integer(int8), pointer, contiguous :: bytes(:), goal(:)
        integer(int8), allocatable :: small(:)
        integer :: chosen

        chosen = 3
        if (present(level)) chosen = level
        call c_f_pointer(c_loc(text), bytes, [len(text, int64)])
        if (method == 'zstd') then
            call zstd_compress(bytes, small, chosen)
        else
            call gzip_compress(bytes, small, chosen)
        end if
        allocate (character(len=size(small, kind=int64)) :: packed)
        call c_f_pointer(c_loc(packed), goal, [size(small, kind=int64)])
        goal = small
    end subroutine pack_text

    pure logical function accepts(list, method)
        !! Whether Accept-Encoding has the method, and not with q=0.
        character(len=*), intent(in) :: list, method
        integer :: first, last, mark

        accepts = .false.
        first = 1
        do while (first <= len(list))
            last = index(list(first:), ',')
            last = merge(len(list), first + last - 2, last == 0)
            mark = scan(list(first:last), ';')
            mark = merge(last + 1, first + mark - 1, mark == 0)
            if (same_word(trim(adjustl(list(first:mark - 1))), method)) accepts = .not. is_zero(list(mark:last))
            first = last + 2
        end do
    end function accepts

    pure logical function is_zero(weight)
        !! Of ";q=0" with any number of zeros behind the point.
        character(len=*), intent(in) :: weight
        integer :: k

        k = index(weight, '=')
        is_zero = .false.
        if (k == 0 .or. k == len(weight)) return
        is_zero = verify(trim(adjustl(weight(k + 1:))), '0.') == 0
    end function is_zero

end module fortweb_packing
