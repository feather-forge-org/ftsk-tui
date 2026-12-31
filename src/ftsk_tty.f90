module ftsk_tty

! |--------------------------------------------------------------------|
! | ftsk-tui - tui for fast task (a fortran task manager)              |
! |                                                                    |
! | about                                                              |
! | -----                                                              |
! | Terminal access of tui in Fortran (posix terminals). `stty`, run   |
! | through execute_command_line, switches the terminal to key-by-key  |
! | input and reports its size. Keys are read as single bytes from     |
! | /dev/tty. Reads time out after a tenth of a second, which tells a  |
! | lone Esc from the start of an arrow key sequence and lets the tui  |
! | notice a resized window.                                           |
! |                                                                    |
! | license : MIT                                                      |
! | author  : Sebastian G. Mutz (sebastian@mutz.science)               |
! |--------------------------------------------------------------------|

!! Terminal input.

  ! basic options
  implicit none
  private

  ! declare public procedures and key codes
  public :: s_tty_raw, s_tty_restore, f_tty_key, s_tty_size
  public :: k_none, k_up, k_down, k_right, k_left, k_delete, k_home, k_end, k_pgup, k_pgdn
  public :: k_resize, k_eof, k_enter, k_escape, k_backspace

  ! values returned by f_tty_key besides ordinary character codes (0-255)
  integer, parameter :: k_none   = -2   !! nothing was pressed within the timeout
  integer, parameter :: k_eof    = -1   !! the terminal went away
  integer, parameter :: k_up = 1001, k_down = 1002, k_right = 1003, k_left = 1004
  integer, parameter :: k_delete = 1005, k_home = 1006, k_end = 1007
  integer, parameter :: k_pgup = 1008, k_pgdn = 1009
  integer, parameter :: k_resize = 1010 !! never returned here; the tui uses it for a size change
  integer, parameter :: k_enter = 13, k_escape = 27, k_backspace = 127

  ! terminal state
  integer            :: key_unit     = 0       !! /dev/tty opened for reading (a negative number)
  logical            :: key_open     = .false. !! true between s_tty_raw and s_tty_restore
  character(len=300) :: saved_state  = ''      !! terminal settings to put back (from stty -g)
  character(len=512) :: scratch_file = ''      !! stty output is passed back through this file

contains


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_tty_raw(scratch, ok)

! ==== Description
!! Switches to single-key input without echo. `scratch` names a file that may be created
!! and deleted. `ok` is false if the terminal could not be set up.

! ==== Declarations
  character(len=*), intent(in)  :: scratch     !! scratch file
  logical         , intent(out) :: ok          !! set up?
  integer                       :: status, ios !! command status, open status

! ==== Instructions

! ---- remember the current settings

  ok = .false.
  scratch_file = scratch
  call execute_command_line('stty -g < /dev/tty > "'//trim(scratch_file)//'" 2> /dev/null', &
                            exitstat=status)
  if (status .ne. 0) return
  call read_first_line(saved_state)
  if (len_trim(saved_state) .eq. 0) return

! ---- raw mode: no line editing, echo, interrupt keys or flow control; Enter arrives as 13;
!      read() may return with nothing after 0.1 s (min 0 time 1)

  call execute_command_line('stty -icanon -echo -isig -ixon -icrnl min 0 time 1 < /dev/tty 2> /dev/null', &
                            exitstat=status)
  if (status .ne. 0) return

! ---- open the keyboard

  open(newunit=key_unit, file='/dev/tty', access='stream', form='unformatted', action='read', iostat=ios)
  if (ios .ne. 0) then
    call s_tty_restore()
    return
  endif
  key_open = .true.
  ok = .true.

end subroutine s_tty_raw


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_tty_restore()

! ==== Description
!! Puts the terminal back the way `s_tty_raw` found it.

! ==== Declarations
  integer :: status !! command status

! ==== Instructions
  ! close the keyboard
  if (key_open) close(key_unit)
  key_open = .false.
  ! hand the saved settings back to stty
  if (len_trim(saved_state) .gt. 0) then
    call execute_command_line('stty '//trim(saved_state)//' < /dev/tty 2> /dev/null', exitstat=status)
    saved_state = ''
  endif

end subroutine s_tty_restore


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_tty_key() result(key)

! ==== Description
!! The next key: a character code (0-255), one of the k_ codes, or k_none if nothing was
!! pressed for a tenth of a second. Arrow, home/end, delete and page keys arrive as escape
!! sequences.

! ==== Declarations
  integer :: key           !! key code
  integer :: b, b1, b2, b3 !! bytes read

! ==== Instructions

! ---- an ordinary key

  key = k_none
  b = read_byte()
  if (b .lt. 0 .or. b .ne. 27) then
    key = b
    return
  endif

! ---- after Esc: "[" or "O" starts an escape sequence; anything else means Esc on its own

  key = k_escape
  b1 = read_byte()
  if (b1 .ne. iachar('[') .and. b1 .ne. iachar('O')) return
  b2 = read_byte()
  select case (b2)
  case (65); key = k_up                       ! A
  case (66); key = k_down                     ! B
  case (67); key = k_right                    ! C
  case (68); key = k_left                     ! D
  case (72); key = k_home                     ! H
  case (70); key = k_end                      ! F
  case (49, 51, 52, 53, 54, 55, 56)           ! 1 3 4 5 6 7 8 followed by ~
    b3 = read_byte()
    if (b3 .ne. 126) return
    select case (b2)
    case (51);         key = k_delete
    case (49, 55);     key = k_home
    case (52, 56);     key = k_end
    case (53);         key = k_pgup
    case (54);         key = k_pgdn
    end select
  end select

end function f_tty_key


! ==================================================================== !
! -------------------------------------------------------------------- !
function read_byte() result(b)

! ==== Description
!! One byte (0-255), k_none on timeout, k_eof on a read error.

! ==== Declarations
  integer          :: b   !! byte read
  character(len=1) :: ch  !! the character
  integer          :: ios !! read status

! ==== Instructions
  ! no keyboard open counts as end of input
  b = k_eof
  if (.not. key_open) return
  ! one byte; a timeout comes back as end-of-file
  read(key_unit, iostat=ios) ch
  if (ios .eq. 0) then
    b = iachar(ch)
  elseif (ios .lt. 0) then
    ! end-of-file here just means "timed out"
    b = k_none
  endif

end function read_byte


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_tty_size(rows, cols)

! ==== Description
!! Terminal size in rows and columns (24 x 80 if it cannot be read).

! ==== Declarations
  integer           , intent(out) :: rows, cols        !! size
  character(len=100)              :: text              !! output of stty size
  integer                         :: status, r, c, ios !! command status, size read, read status

! ==== Instructions
  ! default size
  rows = 24
  cols = 80
  if (len_trim(scratch_file) .eq. 0) return
  ! ask stty for the size and read it from the scratch file
  call execute_command_line('stty size < /dev/tty > "'//trim(scratch_file)//'" 2> /dev/null', &
                            exitstat=status)
  if (status .ne. 0) return
  call read_first_line(text)
  read(text,*, iostat=ios) r, c
  ! keep the size only if it is sensible
  if (ios .eq. 0 .and. r .gt. 0 .and. c .gt. 0) then
    rows = r
    cols = c
  endif

end subroutine s_tty_size


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine read_first_line(text)

! ==== Description
!! First line of the scratch file (which is then deleted).

! ==== Declarations
  character(len=*), intent(out) :: text      !! the line
  integer                       :: unit, ios !! file unit, io status

! ==== Instructions
  ! read the first line, then remove the file
  text = ''
  open(newunit=unit, file=trim(scratch_file), status='old', action='read', iostat=ios)
  if (ios .ne. 0) return
  read(unit,'(A)', iostat=ios) text
  close(unit, status='delete')

end subroutine read_first_line

end module ftsk_tty
