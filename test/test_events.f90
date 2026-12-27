program test_events
    !! Event streams after the HTML standard, in pieces of every size.
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortweb_events
    implicit none

    character(len=1), parameter :: LF = achar(10), CR = achar(13)
    character(len=*), parameter :: STREAM = ': keep-alive'//LF//LF//'data: first'//CR//LF//CR//LF// &
        'event: x'//LF//'data:two'//LF//'data:  lines'//LF//LF//'id: 7'//LF//LF//'event: y'//CR//CR// &
        'data'//CR//CR//'database: z'//LF//LF//'data: last'//LF//LF//'data: half'//LF
    character(len=*), parameter :: EXPECTED = 'message=first;x=two'//LF//' lines;message=;message=last;'
    type(test_suite_t) :: suite
    character(len=:), allocatable :: text
    integer :: step

    call test_suite_init(suite, 'fortweb_events')
    do step = 1, len(STREAM)
        call read_all(STREAM, step, text)
        call test_assert_equal_str(suite, EXPECTED, text, 'events from pieces')
    end do
    call event_text('a'//LF//'b', text, name='n', id='4')
    call test_assert_equal_str(suite, 'id: 4'//LF//'event: n'//LF//'data: a'//LF//'data: b'//LF//LF, text, 'an event')
    call read_all('id: 4'//LF//text, 3, text)
    call test_assert_equal_str(suite, 'n=a'//LF//'b;', text, 'read back')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine read_all(stream, step, all)
        character(len=*), intent(in) :: stream
        integer, intent(in) :: step
        character(len=:), allocatable, intent(inout) :: all
        type(event_reader_t) :: reader
        character(len=:), allocatable :: data, name, found_text
        logical :: found
        integer :: i
        found_text = ''
        do i = 1, len(stream), step
            call reader%add(stream(i:min(len(stream), i + step - 1)))
            do
                call reader%next(data, found, name)
                if (.not. found) exit
                found_text = found_text//name//'='//data//';'
            end do
        end do
        all = found_text
    end subroutine read_all

end program test_events
