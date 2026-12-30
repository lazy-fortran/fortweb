module fortweb_tls
    !! TLS of fortcrypt as the cover of a client, for `client_open` and for whatever else takes a `new_cover`.
    use, intrinsic :: iso_c_binding, only: c_associated, c_f_pointer, c_ptr
    use fortcrypt, only: tls_t, trust_t, tls_start, tls_receive, tls_output, tls_read, tls_write, tls_finish, &
        TLS_READY, TLS_CLOSED, TLS_FAILED
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_UNSUPPORTED
    use fortweb_cover, only: web_cover_t
    implicit none
    private

    public :: tls_cover

    type, extends(web_cover_t) :: tls_cover_t
        type(tls_t) :: tls
        type(trust_t), pointer :: trust => null()
        type(status_t) :: started
    contains
        procedure :: open => open_tls
        procedure :: seal => seal_tls
        procedure :: finish => finish_tls
    end type tls_cover_t

contains

    subroutine tls_cover(cover, host, context)
        !! `context` is the C address of a `trust_t`, such as `trust_system` fills, with the authorities that may vouch for
        !! `host`. Several threads can use the same one, which nobody changes meanwhile.
        class(web_cover_t), allocatable, intent(out) :: cover
        character(len=*), intent(in) :: host
        type(c_ptr), intent(in) :: context
        type(tls_cover_t), allocatable :: new

        allocate (new)
        if (len(host) == 0) then
            new%started = status_fail(STD_ERR_UNSUPPORTED, 'tls: only for clients')
        else if (.not. c_associated(context)) then
            new%started = status_fail(STD_ERR_ARGUMENT, 'tls: no authorities are given')
        else
            call c_f_pointer(context, new%trust)
            call tls_start(new%tls, host, new%started, 'http/1.1')
        end if
        call move_alloc(new, cover)
    end subroutine tls_cover

    subroutine open_tls(self, arrived, plain, reply, status)
        class(tls_cover_t), intent(inout) :: self
        character(len=*), intent(in) :: arrived
        character(len=:), allocatable, intent(inout) :: plain, reply
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: part

        status = self%started
        if (.not. status%ok()) return
        if (len(arrived) > 0) call tls_receive(self%tls, arrived, self%trust)
        call tls_output(self%tls, part)
        call append(reply, part)
        call tls_read(self%tls, part)
        call append(plain, part)
        self%is_ready = self%tls%state == TLS_READY
        self%has_finished = self%tls%state == TLS_CLOSED
        if (self%tls%state == TLS_FAILED) status = status_fail(STD_ERR_DENIED, 'tls: '//self%tls%message)
    end subroutine open_tls

    subroutine seal_tls(self, plain, sealed, status)
        class(tls_cover_t), intent(inout) :: self
        character(len=*), intent(in) :: plain
        character(len=:), allocatable, intent(inout) :: sealed
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: part

        if (self%tls%state /= TLS_READY) then
            status = status_fail(STD_ERR_ARGUMENT, 'tls: the connection is not open')
            return
        end if
        call tls_write(self%tls, plain)
        call tls_output(self%tls, part)
        call append(sealed, part)
    end subroutine seal_tls

    subroutine finish_tls(self, sealed)
        class(tls_cover_t), intent(inout) :: self
        character(len=:), allocatable, intent(inout) :: sealed
        character(len=:), allocatable :: part

        call tls_finish(self%tls)
        call tls_output(self%tls, part)
        call append(sealed, part)
    end subroutine finish_tls

    subroutine append(text, part)
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), intent(in) :: part

        if (.not. allocated(text)) text = ''
        if (len(part) > 0) text = text//part
    end subroutine append

end module fortweb_tls
