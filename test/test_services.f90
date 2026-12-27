module responder
    !! A computer that offers a service, in a thread of its own.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: datagrams_receive, datagrams_send, datagrams_t
    use fortstd_status, only: status_t
    implicit none

    type :: computer_t
        type(datagrams_t) :: datagrams
        character(len=:), allocatable :: question, answers(:)
        integer :: asked = 0
    end type computer_t

contains

    subroutine respond(context)
        !! Is silent to the first question, which counts as lost.
        type(c_ptr), intent(in) :: context
        type(computer_t), pointer :: computer
        type(status_t) :: status
        character(len=:), allocatable :: text, host
        integer :: port, i

        call c_f_pointer(context, computer)
        do while (computer%asked < 2)
            call datagrams_receive(computer%datagrams, text, host, port, status, 5000000000_int64)
            if (.not. status%ok()) return
            computer%asked = computer%asked + 1
            computer%question = text
        end do
        do i = 1, size(computer%answers)
            call datagrams_send(computer%datagrams, trim(computer%answers(i)), host, port, status)
        end do
    end subroutine respond
end module responder

program test_services
    !! The messages are put together here byte by byte from RFC 1035, not with
    !! the code under test.
    use, intrinsic :: iso_c_binding, only: c_loc
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: datagrams_open, network_close
    use fortstd_parallel, only: background_start, background_t, background_wait
    use fortstd_status, only: status_t
    use fortstd_test, only: test_assert, test_assert_equal_int, test_assert_equal_str, test_suite_exit, &
        test_suite_init, test_suite_summary, test_suite_t
    use fortweb_services, only: service_reader_t, service_t, services_find, services_question
    use responder, only: computer_t, respond
    implicit none

    character(len=1), parameter :: O = achar(0)
    character(len=*), parameter :: KIND = achar(6)//'_uscan'//achar(4)//'_tcp'//achar(5)//'local'//O
    character(len=*), parameter :: TIME = O//O//O//'x'
    character(len=*), parameter :: ANSWER = O//O//achar(132)//O//O//O//O//achar(4)//O//O//O//O
    ! byte 12, counted from 0: the kind. Byte 41: "Office 2.1", whose point is no end of a part
    character(len=*), parameter :: POINTER = KIND//O//achar(12)//O//achar(1)//TIME//O//achar(13)// &
        achar(10)//'Office 2.1'//achar(192)//achar(12)
    character(len=*), parameter :: PLACE = achar(192)//achar(41)//O//achar(33)//achar(128)//achar(1)//TIME// &
        O//achar(12)//O//O//O//O//achar(31)//achar(144)//achar(3)//'Mfp'//achar(192)//achar(24)
    character(len=*), parameter :: VALUES = achar(192)//achar(41)//O//achar(16)//achar(128)//achar(1)//TIME// &
        O//achar(20)//achar(7)//'rs=eSCL'//achar(11)//'TY=Mock MFP'
    character(len=*), parameter :: ADDRESS = achar(3)//'mFP'//achar(5)//'local'//O//O//achar(1)//achar(128)// &
        achar(1)//TIME//O//achar(4)//achar(192)//achar(168)//achar(1)//achar(9)
    character(len=*), parameter :: WHOLE = ANSWER//POINTER//PLACE//VALUES//ADDRESS
    character(len=*), parameter :: SCANNERS(2) = [character(len=11) :: '_uscan._tcp', '_uscans._tcp']
    type(test_suite_t) :: suite

    call test_suite_init(suite, 'fortweb_services')
    call question()
    call one_message()
    call several_messages()
    call wrong_messages()
    call finding()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine question()
        character(len=:), allocatable :: text
        call services_question(SCANNERS(:1), text)
        call test_assert_equal_str(suite, O//O//O//O//O//achar(1)//O//O//O//O//O//O// &
            KIND//O//achar(12)//O//achar(1), text, 'the question for one kind')
        call services_question(['_ipp._tcp', '_ftp._tcp'], text)
        call test_assert_equal_int(suite, 12 + 2*(17 + 4), len(text), 'two kinds in one question')
    end subroutine question

    subroutine one_message()
        type(service_reader_t) :: reader
        type(service_t), allocatable :: list(:)
        call reader%add(WHOLE)
        call reader%add(WHOLE)
        call reader%services(SCANNERS, list)
        call test_assert_equal_int(suite, 1, size(list), 'one service, although told twice')
        if (size(list) == 1) call check_service(list(1))
        call reader%services(['_ipp._tcp'], list)
        call test_assert_equal_int(suite, 0, size(list), 'none of another kind')
    end subroutine one_message

    subroutine check_service(service)
        type(service_t), intent(in) :: service
        call test_assert_equal_str(suite, 'Office 2.1', service%name, 'name')
        call test_assert_equal_str(suite, '_uscan._tcp', service%kind, 'kind')
        call test_assert_equal_str(suite, 'Mfp.local', service%host, 'host')
        call test_assert_equal_int(suite, 8080, service%port, 'port')
        call test_assert_equal_str(suite, '192.168.1.9', service%address, 'address')
        call test_assert_equal_str(suite, 'eSCL', service%value('rs'), 'a value')
        call test_assert_equal_str(suite, 'Mock MFP', service%value('ty'), 'a key in other letters')
        call test_assert_equal_str(suite, '', service%value('s'), 'no value')
    end subroutine check_service

    subroutine several_messages()
        !! The address first, then the name and place.
        type(service_reader_t) :: reader
        type(service_t), allocatable :: list(:)
        character(len=*), parameter :: HEAD = O//O//achar(132)//O//O//O//O
        call reader%add(HEAD//achar(1)//O//O//O//O//ADDRESS)
        call reader%services(SCANNERS, list)
        call test_assert_equal_int(suite, 0, size(list), 'no service from an address')
        call reader%add(HEAD//achar(1)//O//O//O//O//POINTER)
        call reader%services(SCANNERS, list)
        call test_assert_equal_int(suite, 0, size(list), 'nor without a place')
        call reader%add(HEAD//achar(2)//O//O//O//O//POINTER//PLACE)
        call reader%services(SCANNERS, list)
        call test_assert_equal_int(suite, 1, size(list), 'a service from three messages')
        if (size(list) == 1) call test_assert_equal_str(suite, '192.168.1.9', list(1)%address, 'and its address')
    end subroutine several_messages

    subroutine wrong_messages()
        !! Every beginning of a message, every byte replaced, and a name that
        !! points to itself: nothing is read past the end.
        type(service_t), allocatable :: list(:)
        character(len=len(WHOLE)) :: changed
        integer :: i, k, found
        found = 0
        do i = 0, len(WHOLE) - 1
            block
                type(service_reader_t) :: reader
                call reader%add(WHOLE(:i))
                call reader%services(SCANNERS, list)
                found = found + size(list)
            end block
        end do
        call test_assert_equal_int(suite, 0, found, 'nothing from a part of a message')
        found = 0
        do i = 1, len(WHOLE)
            do k = 0, 255, 15
                block
                    type(service_reader_t) :: reader
                    changed = WHOLE
                    changed(i:i) = achar(k)
                    call reader%add(changed)
                    call reader%services(SCANNERS, list)
                    found = max(found, size(list))
                end block
            end do
        end do
        call test_assert(suite, found <= 1, 'changed messages are read or refused')
        block
            type(service_reader_t) :: reader
            call reader%add(ANSWER//achar(192)//achar(12)//repeat(O, 40))
            call reader%services(SCANNERS, list)
            call test_assert_equal_int(suite, 0, size(list), 'a name that points to itself')
        end block
    end subroutine wrong_messages

    subroutine finding()
        type(computer_t), target :: computer
        type(background_t) :: thread
        type(service_t), allocatable :: list(:)
        type(status_t) :: status
        character(len=:), allocatable :: text
        call datagrams_open(computer%datagrams, status)
        if (.not. status%ok()) error stop 'no port'
        computer%answers = [character(len=len(WHOLE)) :: 'no message', WHOLE]
        call background_start(thread, respond, c_loc(computer))
        call services_find(SCANNERS, list, status, 1000000000_int64, '127.0.0.1', computer%datagrams%port)
        call background_wait(thread)
        call test_assert(suite, status%ok(), 'ask')
        call test_assert_equal_int(suite, 1, size(list), 'found, although the first question was lost')
        if (size(list) == 1) call check_service(list(1))
        call services_question(SCANNERS, text)
        call test_assert_equal_str(suite, text, computer%question, 'what was asked')
        call services_find(SCANNERS, list, status, 100000000_int64, '127.0.0.1', computer%datagrams%port)
        call test_assert(suite, status%ok() .and. size(list) == 0, 'silence is no error')
        call network_close(computer%datagrams, status)
    end subroutine finding
end program test_services
