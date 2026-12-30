module fortweb_cover
    !! The place for encryption, such as TLS: bytes in, bytes out, without any
    !! connection. A library supplies an extension of `web_cover_t`, and the
    !! hub and the fetcher send and receive through it.
    use, intrinsic :: iso_c_binding, only: c_ptr
    use fortstd_status, only: status_t
    implicit none
    private

    public :: new_cover

    type, abstract, public :: web_cover_t
        !! One side of one connection. A cover keeps what is not yet a whole
        !! record. It appends to `reply` and `sealed` and never waits.
        logical :: is_ready = .false.       ! texts may be sealed now
        logical :: has_finished = .false.   ! the other side has said that it sends no more
    contains
        procedure(open_cover), deferred :: open
        procedure(seal_cover), deferred :: seal
        procedure(finish_cover), deferred :: finish
    end type web_cover_t

    abstract interface
        subroutine new_cover(cover, host, context)
            !! One for a new connection. `host` is empty for a server, else the
            !! name whose certificate the server has to show.
            import :: c_ptr, web_cover_t
            class(web_cover_t), allocatable, intent(out) :: cover
            character(len=*), intent(in) :: host
            type(c_ptr), intent(in) :: context
        end subroutine new_cover

        subroutine open_cover(self, arrived, plain, reply, status)
            !! `arrived` came from the other side and may be empty, as in the
            !! first call for a client, which speaks first. `plain` is what it
            !! contains, `reply` has to be sent. After an error `reply` is
            !! still sent, and the connection ends.
            import :: web_cover_t, status_t
            class(web_cover_t), intent(inout) :: self
            character(len=*), intent(in) :: arrived
            character(len=:), allocatable, intent(inout) :: plain, reply
            type(status_t), intent(out) :: status
        end subroutine open_cover

        subroutine seal_cover(self, plain, sealed, status)
            import :: web_cover_t, status_t
            class(web_cover_t), intent(inout) :: self
            character(len=*), intent(in) :: plain
            character(len=:), allocatable, intent(inout) :: sealed
            type(status_t), intent(out) :: status
        end subroutine seal_cover

        subroutine finish_cover(self, sealed)
            !! Says that this side sends no more, so that nobody can cut a text
            !! unnoticed.
            import :: web_cover_t
            class(web_cover_t), intent(inout) :: self
            character(len=:), allocatable, intent(inout) :: sealed
        end subroutine finish_cover
    end interface

end module fortweb_cover
