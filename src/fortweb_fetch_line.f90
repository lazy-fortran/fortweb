module fortweb_fetch_line
    !! What happens on one line of a fetcher, from the search for the address
    !! to the last byte of the answer.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: fnv1a_string
    use fortstd_lookup, only: lookup_answer_t, lookup_ask
    use fortstd_network, only: network_close
    use fortstd_ready, only: network_connect_begin, network_connect_end, network_receive_now, network_send_now, &
        ready_add, ready_change, ready_remove
    use fortstd_status, only: status_fail, status_t, STD_ERR_DENIED, STD_ERR_IO
    use fortstd_system, only: time_steady
    use fortweb_fetch_answer, only: take_body, take_head
    use fortweb_fetch_state
    implicit none
    private

    public :: line_take, line_begin, line_found, line_connect, line_write, line_read, line_fail, line_drop, line_of_goal

contains

    ! lines come and go

    subroutine line_take(state, place)
        !! A free line, `place` is its number.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(out) :: place
        type(line_t), allocatable :: grown(:)
        integer(int64), allocatable :: more_goals(:)
        integer, allocatable :: more(:)

        if (state%n_free > 0) then
            place = state%free(state%n_free)
            state%n_free = state%n_free - 1
        else
            if (state%n == size(state%lines)) then
                allocate (grown(2*state%n), more(2*state%n), more_goals(2*state%n))
                grown(:state%n) = state%lines
                more_goals = 0
                more_goals(:state%n) = state%goals
                call move_alloc(grown, state%lines)
                call move_alloc(more, state%free)
                call move_alloc(more_goals, state%goals)
            end if
            state%n = state%n + 1
            place = state%n
        end if
        state%last_number = state%last_number + 1
        state%lines(place)%tag = PLACES*state%last_number + place
    end subroutine line_take

    subroutine line_drop(state, place)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(line_t) :: nobody

        if (state%goals(place) /= 0) state%n_resting = state%n_resting - 1
        state%goals(place) = 0
        call hang_up(state, state%lines(place))
        state%lines(place) = nobody
        state%n_free = state%n_free + 1
        state%free(state%n_free) = place
    end subroutine line_drop

    subroutine hang_up(state, line)
        type(fetch_state_t), intent(in) :: state
        type(line_t), intent(inout) :: line
        type(status_t) :: ignored

        call ready_remove(state%ready, line%connection)
        call network_close(line%connection, ignored)
        line%reads = .false.
        line%writes = .false.
        if (allocated(line%cover)) deallocate (line%cover)
        if (allocated(line%sealed)) deallocate (line%sealed)
        if (allocated(line%rest)) deallocate (line%rest)
        line%first = 1
    end subroutine hang_up

    pure subroutine goal_text(task, text)
        type(task_t), intent(in) :: task
        character(len=:), allocatable, intent(out) :: text

        text = task%scheme//' '//achar(modulo(task%port, 256))//achar(task%port/256)//task%host
    end subroutine goal_text

    integer function line_of_goal(state, task) result(place)
        !! One that rests after an answer from the same server, else 0. The
        !! texts are compared too, since names with the same hash can be made.
        type(fetch_state_t), intent(inout) :: state
        type(task_t), intent(in) :: task
        character(len=:), allocatable :: text

        call goal_text(task, text)
        place = findloc(state%goals(:state%n), ior(fnv1a_string(text), 1_int64), 1)
        if (place == 0) return
        if (state%lines(place)%goal /= text) then
            place = 0
            return
        end if
        state%goals(place) = 0
        state%n_resting = state%n_resting - 1
    end function line_of_goal

    subroutine set_interest(state, line, reads, writes)
        type(fetch_state_t), intent(in) :: state
        type(line_t), intent(inout) :: line
        logical, intent(in) :: reads, writes
        type(status_t) :: ignored

        if ((line%reads .eqv. reads) .and. (line%writes .eqv. writes)) return
        line%reads = reads
        line%writes = writes
        call ready_change(state%ready, line%connection, line%tag, ignored, reads=reads, writes=writes)
    end subroutine set_interest

    subroutine wait_at_most(state, line, time)
        type(fetch_state_t), intent(in) :: state
        type(line_t), intent(inout) :: line
        integer(int64), intent(in) :: time

        line%deadline = min(line%task%deadline, state%now + time)
    end subroutine wait_at_most

    ! the end of a task

    subroutine finish(state, place, stays)
        !! The task goes to those that are done, and the line may rest.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        logical, intent(in) :: stays
        type(task_t), pointer :: task

        associate (line => state%lines(place))
            task => line%task
            line%task => null()
            if (allocated(line%address)) task%answer%address = line%address
            if (allocated(task%answer%body)) then
                if (task%n_body < len(task%answer%body, int64)) task%answer%body = task%answer%body(:task%n_body)
            end if
            if (allocated(task%answer%flow)) call task%answer%flow%close()
            task%answer%time_ended = time_steady() - task%started
            if (associated(state%last_done)) then
                state%last_done%next => task
            else
                state%first_done => task
            end if
            state%last_done => task
            state%n_running = state%n_running - 1
            if (stays .and. state%limits%resting > 0 .and. .not. allocated(line%rest)) then
                if (state%n_resting >= state%limits%resting) call drop_a_resting_one(state)
                line%step = RESTS
                line%is_used = .true.
                line%deadline = state%now + state%limits%rest
                call goal_text(task, line%goal)
                state%goals(place) = ior(fnv1a_string(line%goal), 1_int64)
                state%n_resting = state%n_resting + 1
                call set_interest(state, line, reads=.true., writes=.false.)
                return
            end if
        end associate
        call line_drop(state, place)
    end subroutine finish

    subroutine drop_a_resting_one(state)
        !! In turn, so that a server that is asked often is likely to stay.
        type(fetch_state_t), intent(inout) :: state

        do
            state%hand = modulo(state%hand, state%n) + 1
            if (state%goals(state%hand) == 0) cycle
            call line_drop(state, state%hand)
            return
        end do
    end subroutine drop_a_resting_one

    recursive subroutine line_fail(state, place, status)
        !! Tries the next address, or a new connection instead of an old one
        !! that the server has closed meanwhile. Else that was all.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t), intent(in) :: status
        logical :: is_late

        associate (line => state%lines(place), task => state%lines(place)%task)
            is_late = state%now >= task%deadline
            if ((line%step == CONNECTS .or. line%step == GREETS) .and. .not. is_late .and. &
                    task%n_tried < task%addresses%n) then
                call hang_up(state, line)
                call line_connect(state, place)
                return
            end if
            if (line%is_used .and. task%may_repeat .and. .not. is_late .and. &
                    (line%step == SENDS .or. line%step == READS_HEAD) .and. .not. allocated(line%rest)) then
                call hang_up(state, line)
                line%is_used = .false.
                task%may_repeat = .false.
                task%sent = 0
                call line_begin(state, place)
                return
            end if
            task%answer%status = status
        end associate
        call finish(state, place, .false.)
    end subroutine line_fail

    ! the way to the server

    recursive subroutine line_begin(state, place)
        !! With a task and without a connection, or with one that has rested.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place

        associate (line => state%lines(place))
            line%task%answer%time_connected = 0
            if (line%is_used) then
                line%task%answer%time_connected = max(1_int64, state%now - line%task%started)
                call begin_sending(state, place)
            else if (line%task%addresses%n > 0) then
                line%task%n_tried = 0
                call line_connect(state, place)
            else
                line%step = LOOKS_UP
                call lookup_ask(state%lookup, line%task%host, line%tag)
                call wait_at_most(state, line, LONGEST/2)
            end if
        end associate
    end subroutine line_begin

    recursive subroutine line_found(state, place, found)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(lookup_answer_t), intent(in) :: found

        if (.not. found%status%ok()) then
            call line_fail(state, place, found%status)
            return
        end if
        state%lines(place)%task%addresses = found%addresses
        call line_connect(state, place)
    end subroutine line_found

    recursive subroutine line_connect(state, place)
        !! To the next address that is allowed.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t) :: status

        associate (line => state%lines(place), task => state%lines(place)%task)
            line%step = CONNECTS
            status = status_fail(STD_ERR_DENIED, 'no address of '//task%host//' is allowed')
            do while (task%n_tried < task%addresses%n)
                task%n_tried = task%n_tried + 1
                line%address = task%addresses%items(task%n_tried)%s
                if (associated(state%allows)) then
                    if (.not. state%allows(line%address, state%context)) cycle
                end if
                call network_connect_begin(line%connection, line%address, task%port, status)
                if (status%ok()) call ready_add(state%ready, line%connection, line%tag, status, reads=.false., &
                    writes=.true.)
                if (status%ok()) then
                    line%reads = .false.
                    line%writes = .true.
                    call wait_at_most(state, line, state%limits%connect)
                    return
                end if
                call hang_up(state, line)
            end do
            if (allocated(line%address)) deallocate (line%address)
        end associate
        call line_fail(state, place, status)
    end subroutine line_connect

    recursive subroutine is_connected(state, place)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t) :: status

        associate (line => state%lines(place), task => state%lines(place)%task)
            call network_connect_end(line%connection, status)
            if (.not. status%ok()) then
                call line_fail(state, place, status)
                return
            end if
            task%answer%time_connected = state%now - task%started
            if (task%scheme == 'https') then
                line%step = GREETS
                call wait_at_most(state, line, state%limits%connect)
                call state%cover(line%cover, task%host, state%cover_context)
                call uncover(line, '', status)
                call set_interest(state, line, reads=.true., writes=allocated(line%sealed))
                if (.not. status%ok()) call line_fail(state, place, status)
                return
            end if
        end associate
        call begin_sending(state, place)
    end subroutine is_connected

    subroutine uncover(line, arrived, status)
        !! What arrives goes to `line%rest`, what has to be sent to `sealed`.
        type(line_t), intent(inout) :: line
        character(len=*), intent(in) :: arrived
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: plain, reply

        plain = ''
        reply = ''
        call line%cover%open(arrived, plain, reply, status)
        call keep(line, plain)
        if (len(reply) == 0) return
        if (allocated(line%sealed)) reply = line%sealed(line%n_sealed + 1:)//reply
        call move_alloc(reply, line%sealed)
        line%n_sealed = 0
    end subroutine uncover

    subroutine keep(line, text)
        type(line_t), intent(inout) :: line
        character(len=*), intent(in) :: text

        if (len(text) == 0) return
        if (allocated(line%rest)) then
            line%rest = line%rest(line%first:)//text
        else
            line%rest = text
        end if
        line%first = 1
    end subroutine keep

    ! the request

    recursive subroutine begin_sending(state, place)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t) :: status

        associate (line => state%lines(place), task => state%lines(place)%task)
            line%step = SENDS
            line%searched = 0
            call wait_at_most(state, line, state%limits%idle)
            if (allocated(line%cover)) then
                if (.not. allocated(line%sealed)) line%sealed = ''
                call line%cover%seal(task%text, line%sealed, status)
                task%sent = len(task%text, int64)
                if (.not. status%ok()) then
                    call line_fail(state, place, status)
                    return
                end if
            end if
        end associate
        call line_write(state, place)
    end subroutine begin_sending

    recursive subroutine line_write(state, place)
        !! After the system has said that there is room.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t) :: status
        integer(int64) :: sent, rest

        if (state%lines(place)%step == CONNECTS) then
            call is_connected(state, place)
            return
        end if
        associate (line => state%lines(place), task => state%lines(place)%task)
            sent = 0
            rest = 0
            if (allocated(line%sealed)) then
                call network_send_now(line%connection, line%sealed(line%n_sealed + 1:), sent, status)
                line%n_sealed = line%n_sealed + sent
                rest = len(line%sealed, int64) - line%n_sealed
                if (rest == 0) then
                    deallocate (line%sealed)
                    line%n_sealed = 0
                end if
            else if (line%step == SENDS) then
                call network_send_now(line%connection, task%text(task%sent + 1:), sent, status)
                task%sent = task%sent + sent
                rest = len(task%text, int64) - task%sent
            end if
            if (.not. status%ok()) then
                ! the server may have answered before it closed
                call set_interest(state, line, reads=.true., writes=.false.)
                call line_read(state, place)
                return
            end if
            if (sent > 0) call wait_at_most(state, line, state%limits%idle)
            ! an answer may come before all is sent
            call set_interest(state, line, reads=.true., writes=rest > 0)
            if (line%step == SENDS .and. rest == 0) line%step = READS_HEAD
        end associate
    end subroutine line_write

    ! the answer

    recursive subroutine line_read(state, place)
        !! After the system has said that something has arrived.
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        type(status_t) :: status
        integer(int64) :: got
        logical :: finished

        associate (line => state%lines(place))
            if (line%step == CONNECTS) then
                call is_connected(state, place)
                return
            end if
            call network_receive_now(line%connection, state%buffer, got, finished, status)
            if (line%step == RESTS) then
                ! nothing was asked, so this can only be the end
                call line_drop(state, place)
                return
            end if
            if (status%ok() .and. got == 0 .and. .not. finished) return
            if (got > 0) call wait_at_most(state, line, state%limits%idle)
            if (status%ok()) then
                if (allocated(line%cover)) then
                    call uncover(line, state%buffer(:got), status)
                    if (line%cover%has_finished) finished = .true.
                    if (allocated(line%sealed)) call set_interest(state, line, reads=.true., writes=.true.)
                else
                    call keep(line, state%buffer(:got))
                end if
            end if
            if (.not. status%ok()) then
                call line_fail(state, place, status)
                return
            end if
            if (line%step == GREETS) then
                call go_on_greeting(state, place, finished)
                return
            end if
        end associate
        call use_arrived(state, place, finished)
    end subroutine line_read

    recursive subroutine go_on_greeting(state, place, finished)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        logical, intent(in) :: finished

        associate (line => state%lines(place))
            if (line%cover%is_ready) then
                call begin_sending(state, place)
            else if (finished) then
                call line_fail(state, place, status_fail(STD_ERR_IO, 'the server ended the greeting'))
            else
                call set_interest(state, line, reads=.true., writes=allocated(line%sealed))
            end if
        end associate
    end subroutine go_on_greeting

    recursive subroutine use_arrived(state, place, finished)
        type(fetch_state_t), intent(inout) :: state
        integer, intent(in) :: place
        logical, intent(in) :: finished
        type(status_t) :: status
        logical :: is_done, has_ended

        associate (line => state%lines(place), task => state%lines(place)%task)
            if (line%step /= READS_BODY) then
                if (allocated(line%rest)) call take_head(state, line, task, status)
                if (status%ok() .and. finished .and. line%step /= READS_BODY) &
                    status = status_fail(STD_ERR_IO, 'the server ended the connection without an answer')
                if (.not. status%ok()) then
                    call line_fail(state, place, status)
                    return
                end if
                if (line%step /= READS_BODY) return
            end if
            call take_body(line, task, finished, is_done, has_ended, status)
            if (.not. status%ok()) then
                call line_fail(state, place, status)
            else if (is_done) then
                ! the rest of a request that nobody wants would be taken for the next one
                call finish(state, place, has_ended .and. task%answer%head%stays .and. .not. finished .and. &
                    task%sent == len(task%text, int64) .and. .not. allocated(line%sealed))
            end if
        end associate
    end subroutine use_arrived

end module fortweb_fetch_line
