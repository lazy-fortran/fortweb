module fortweb_fetch_answer
    !! The answer to a request of a fetcher as it arrives.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_fail, status_t, STD_ERR_FORMAT, STD_ERR_IO
    use fortweb_body, only: body_begin, body_next, body_until_end, BODY_DONE, BODY_NEEDS_MORE, BODY_PIECE, BODY_WRONG
    use fortweb_fetch_state
    use fortweb_head, only: head_length, head_parse
    implicit none
    private

    public :: take_head, take_body

contains

    subroutine take_head(state, line, task, status)
        type(fetch_state_t), intent(in) :: state
        type(line_t), intent(inout) :: line
        type(task_t), intent(inout) :: task
        type(status_t), intent(out) :: status
        integer(int64) :: last
        integer :: n

        do
            last = min(len(line%rest, int64), line%first + state%limits%head_size - 1)
            n = head_length(line%rest(line%first:last), line%searched)
            if (n == 0) then
                line%searched = int(last - line%first + 1)
                if (line%searched >= state%limits%head_size) status = status_fail(STD_ERR_FORMAT, 'the head is too long')
                return
            end if
            task%answer%head_text = line%rest(line%first:line%first + n - 1)
            call head_parse(task%answer%head_text, .true., task%answer%head)
            line%first = line%first + n
            line%searched = 0
            if (task%answer%head%refusal /= 0) then
                status = status_fail(STD_ERR_FORMAT, 'the head of the answer is wrong')
                return
            end if
            ! "100 Continue" and the like come before the answer
            if (task%answer%head%status >= 200 .or. task%answer%head%status == 101) exit
            if (line%first > len(line%rest, int64)) then
                deallocate (line%rest)
                line%first = 1
                return
            end if
        end do
        task%answer%code = task%answer%head%status
        task%answer%time_answered = state%now - task%started
        call body_begin(line%body, task%answer%head, .true., task%is_head)
        task%n_body = 0
        line%step = READS_BODY
        if (allocated(task%answer%flow)) return
        allocate (character(len=min(task%answer%head%size, task%most_body, 1048576_int64)) :: task%answer%body)
    end subroutine take_head

    subroutine take_body(line, task, finished, is_done, has_ended, status)
        !! `has_ended` says that the server has nothing more to send for this
        !! answer, which it still has if the answer was cut.
        type(line_t), intent(inout) :: line
        type(task_t), intent(inout) :: task
        logical, intent(in) :: finished
        logical, intent(out) :: is_done, has_ended
        type(status_t), intent(out) :: status
        character(len=0) :: nothing
        integer(int64) :: from, to, room
        integer :: outcome

        is_done = .true.
        has_ended = .false.
        do
            if (allocated(line%rest)) then
                call body_next(line%body, line%rest, line%first, len(line%rest, int64), outcome, from, to, finished)
            else
                line%first = 1
                call body_next(line%body, nothing, line%first, 0_int64, outcome, from, to, finished)
            end if
            select case (outcome)
            case (BODY_PIECE)
                room = task%most_body - task%n_body
                call add_piece(task, line%rest(from:min(to, from + room - 1)))
                if (to - from + 1 > room) exit
            case (BODY_DONE)
                has_ended = .true.
                task%answer%is_whole = .true.
                ! with a cover an end that the server has not announced may be the work of somebody else
                if (body_until_end(line%body) .and. allocated(line%cover)) task%answer%is_whole = line%cover%has_finished
                exit
            case (BODY_WRONG)
                status = status_fail(STD_ERR_IO, 'the body of the answer is wrong or ends too early')
                exit
            case (BODY_NEEDS_MORE)
                is_done = finished
                exit
            end select
        end do
        if (allocated(task%answer%flow) .and. is_done) call task%answer%flow%take('', .true.)
        if (.not. allocated(line%rest)) return
        if (line%first <= len(line%rest, int64)) return
        deallocate (line%rest)
        line%first = 1
    end subroutine take_body

    subroutine add_piece(task, piece)
        type(task_t), intent(inout) :: task
        character(len=*), intent(in) :: piece
        character(len=:), allocatable :: grown
        integer(int64) :: needed

        needed = task%n_body + len(piece, int64)
        if (allocated(task%answer%flow)) then
            call task%answer%flow%take(piece, .false.)
        else
            if (needed > len(task%answer%body, int64)) then
                allocate (character(len=max(needed, min(task%most_body, 2*task%n_body))) :: grown)
                grown(:task%n_body) = task%answer%body(:task%n_body)
                call move_alloc(grown, task%answer%body)
            end if
            task%answer%body(task%n_body + 1:needed) = piece
        end if
        task%n_body = needed
    end subroutine add_piece

end module fortweb_fetch_answer
