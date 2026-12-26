module fortweb_proc
    !! Processes through the C library (Linux) and random text.
    use, intrinsic :: iso_c_binding
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_system, only: random_bytes
    implicit none
    private

    public :: &
        proc_exit, &
        proc_fork, &
        proc_wait_any, &
        random_hex

    interface
        function c_fork() bind(C, name='fork') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_fork

        function c_waitpid(pid, status, options) bind(C, name='waitpid') result(rc)
            import :: c_int
            integer(c_int), value :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int) :: rc
        end function c_waitpid

        subroutine c_exit(status) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: status
        end subroutine c_exit
    end interface

contains

    function proc_fork() result(pid)
        !! 0 in the child, the child's id in the parent, negative on failure.
        integer :: pid

        pid = int(c_fork())
    end function proc_fork

    subroutine proc_wait_any(pid, status)
        !! Blocks until a child ends; pid is negative when there is none.
        integer, intent(out) :: pid, status
        integer(c_int) :: st

        st = 0
        pid = int(c_waitpid(-1_c_int, st, 0_c_int))
        status = int(st)
    end subroutine proc_wait_any

    subroutine proc_exit(status)
        !! Ends the process at once, without flushing the parent's buffers twice.
        integer, intent(in) :: status

        call c_exit(int(status, c_int))
    end subroutine proc_exit

    function random_hex(nbytes, stat) result(hex)
        !! `nbytes` bytes that nobody can predict as lowercase hex.
        integer, intent(in) :: nbytes
        integer, intent(out) :: stat
        character(len=:), allocatable :: hex
        character(kind=c_char) :: buf(nbytes)
        character(len=16), parameter :: DIGITS = '0123456789abcdef'
        type(status_t) :: status
        integer :: i, b

        hex = ''
        stat = 1
        call random_bytes(buf, int(nbytes, int64), status)
        if (.not. status%ok()) return
        hex = repeat(" ", 2*nbytes)
        do i = 1, nbytes
            b = ichar(buf(i))
            hex(2*i - 1:2*i - 1) = DIGITS(b/16 + 1:b/16 + 1)
            hex(2*i:2*i) = DIGITS(mod(b, 16) + 1:mod(b, 16) + 1)
        end do
        stat = 0
    end function random_hex

end module fortweb_proc
