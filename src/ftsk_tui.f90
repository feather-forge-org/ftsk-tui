module ftsk_tui

! |--------------------------------------------------------------------|
! | ftsk-tui - tui for fast task (a fortran task manager)              |
! |                                                                    |
! | about                                                              |
! | -----                                                              |
! | Full-screen terminal interface (ftsk-tui). Task logic is in        |
! | ftsk_tsk and terminal access in ftsk_tty; this module draws the    |
! | screen and turns keys into calls. State is kept in module          |
! | variables: there is exactly one screen.                            |
! |                                                                    |
! | Layout (rows): banner with the tabs (tasks, calendar, archive,     |
! | config, info), a bar and the name, title bar, headings, the list,  |
! | a rule with the details of the selected task, a rule, two help     |
! | lines, a row for messages and a prompt row. The calendar tab has a |
! | month grid above its list. Colours: the palette of ftsk_pal and    |
! | ftsk_con (24-bit, Zenburn-like, theme independent).                |
! |                                                                    |
! | license : MIT                                                      |
! | author  : Sebastian G. Mutz (sebastian@mutz.science)               |
! |--------------------------------------------------------------------|

!! Terminal user interface.

  ! load modules
  use :: ftsk_api, only: i4 => ftsk_i4, &
                          c_esc => ftsk_c_esc, c_reset => ftsk_c_reset, c_bold => ftsk_c_bold, c_max_tag => ftsk_max_tag, &
                          app_title => ftsk_app_title, about_ftsk => ftsk_about_ftsk, about_author => ftsk_about_author, &
                          about_code => ftsk_about_code, about_licence => ftsk_about_licence, &
                          p_dim => ftsk_p_dim, p_red => ftsk_p_red, p_yellow => ftsk_p_yellow, p_cyan => ftsk_p_cyan, &
                          ftsk_typ_task, ftsk_typ_query, &
                          ftsk_date2num, ftsk_num2date, ftsk_days_in_month, ftsk_weekday, ftsk_add_months, &
                          ftsk_date2key, ftsk_date2str, ftsk_time2str, ftsk_num2abb, ftsk_lower, ftsk_today, &
                          ftsk_load_config, ftsk_read_tasks, ftsk_get_task_directory, ftsk_set_task_directory, ftsk_ensure_dir, &
                          ftsk_set_theme, ftsk_get_theme, ftsk_get_themes, &
                          ftsk_apply_line, ftsk_task_line, &
                          ftsk_parse_query, ftsk_query_tasks, ftsk_is_overdue, &
                          ftsk_add_task, ftsk_save_task, ftsk_finish_task, ftsk_delete_task, ftsk_delete_archived, &
                          ftsk_clear_archive, &
                          ftsk_task_row, ftsk_row_header, ftsk_due_label, ftsk_archive_header, ftsk_archive_row, ftsk_isatty
  use :: ftsk_pal, only: s_pal_init, p_base, p_bg_banner, p_bg_title, p_bg_head, p_bg_sel, p_fg, p_rule, p_orange
  use :: ftsk_tty, only: s_tty_raw, s_tty_restore, f_tty_key, s_tty_size, &
                          k_none, k_up, k_down, k_right, k_left, k_delete, k_home, k_end, k_pgup, &
                          k_pgdn, k_resize, k_eof, k_enter, k_escape, k_backspace
  use, intrinsic :: iso_fortran_env, only: output_unit, std_e => error_unit

  ! basic options
  implicit none
  private

  ! declare public procedures
  public :: s_run_tui

  ! layout
  integer, parameter :: detail_rows   = 11   !! lines in the details block (ten fields and an empty row)
  integer, parameter :: min_list_rows = 2    !! task rows that are always kept
  integer, parameter :: text_len      = 1200 !! longest line typed in a prompt

  ! the tabs, left to right
  integer, parameter :: n_tabs  = 5 !! number of tabs
  integer, parameter :: t_tasks = 1 !! tab: open tasks
  integer, parameter :: t_cal   = 2 !! tab: calendar
  integer, parameter :: t_arch  = 3 !! tab: archive
  integer, parameter :: t_conf  = 4 !! tab: config
  integer, parameter :: t_info  = 5 !! tab: info

  ! cheat sheet of the info tab: a header, then the keywords (first 8 columns), short forms, meanings and values
  character(len=80), parameter :: sheet(12) = [character(len=80) :: &
    '  Keyword  Short  Meaning      Values', &
    '  pr:      :      priority     1 (highest) to 3 (lowest)', &
    '  sc:             scope        1 (small) to 3 (large)', &
    '  due:     @      due date     today, tomorrow, a weekday (fri), YYYY-MM-DD,', &
    '                               +3d / +2w / +1y (from today), or none', &
    '  tim:     _      time of day  HHMM, e.g. 0930; needs a due date', &
    '  prog:    %      progress     0 to 99 (percent); finishing sets 100', &
    '  tag:     +      tags         words separated by commas (code,work), or', &
    '                               repeat the keyword (tag:code tag:work)', &
    '  re:             repeat       Np: N a number, p the period d, w, m or y', &
    '                               (e.g. 2w); finishing creates the next one', &
    '  note:           note         text to the end of the line, so write it last']

  ! state
  type(ftsk_typ_task) , allocatable :: all_tasks(:)               !! every open task
  type(ftsk_typ_task) , allocatable :: arch_tasks(:)              !! every archived task
  type(ftsk_typ_task) , allocatable :: view(:)                    !! the tasks shown: filtered and sorted
  type(ftsk_typ_query)              :: query                      !! current filter and sort
  character(len=128)                :: filter_line      = ''      !! last text typed at "filter>"
  integer                           :: tab              = 1       !! the current tab (t_tasks ... t_info)
  integer                           :: slot_sel(n_tabs) = 1       !! selected row of each tab
  integer                           :: slot_top(n_tabs) = 1       !! first visible row of each tab
  integer(i4)                       :: cal_day          = 0       !! day number of the date selected in the calendar
  logical                           :: cal_has(31)      = .false. !! calendar: does day 1..31 have tasks?
  character(len=200)                :: message          = ''      !! one-line feedback, cleared by the next key
  character(len=64)   , allocatable :: themes(:)                  !! names of the themes (config tab)
  character(len=32)                 :: theme_now        = ''      !! the theme in use
  character(len=100)                :: prompt_hint      = ''      !! words that can be typed in a prompt
  integer                           :: sel              = 1       !! selected row of view
  integer                           :: top              = 1       !! first visible row of view
  integer                           :: rows             = 24      !! terminal rows
  integer                           :: cols             = 80      !! terminal columns
  integer(i4)                       :: drawn_day        = 0       !! day number when the screen was last drawn

  ! tab labels, month names for the calendar title and the sort keys
  character(len=8), parameter :: tab_name(n_tabs) = &
  & [character(len=8) :: 'Tasks', 'Calendar', 'Archive', 'Config', 'Info']
  character(len=9), parameter :: month_name(12)   = &
  & [character(len=9) :: 'January', 'February', 'March', 'April', 'May', &
    'June', 'July', 'August', 'September', 'October', 'November', 'December']
  character(len=8), parameter :: sort_order(4)    = &
  & [character(len=8) :: 'due', 'pr', 'tag', 'score']

contains

! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_run_tui()

! ==== Description
!! Runs the interface until the user quits.

! ==== Declarations
  character(len=512) :: dir         !! task directory (the scratch file for stty goes there)
  logical            :: ok          !! terminal set up?
  integer            :: key, status !! key pressed, directory status
  integer(i4)        :: today(3)    !! today

! ==== Instructions

! ---- the theme gives the colours

  ! load the saved settings and take the colours from the theme
  call ftsk_load_config()
  call s_pal_init()

! ---- needs a terminal

  ! the interface needs a terminal for both input and output
  if (.not. ftsk_isatty(0) .or. .not. ftsk_isatty(1)) then
    write(std_e,'(A)') 'ftsk: the TUI needs an interactive terminal.'
    return
  endif
  ! single-key input; the scratch file for stty lives in the task directory
  call ftsk_get_task_directory(dir)
  call ftsk_ensure_dir(trim(dir), status)
  call s_tty_raw(trim(dir)//'/tty.tmp', ok)
  if (.not. ok) then
    write(std_e,'(A)') 'ftsk: could not switch the terminal to key-by-key input (is stty available?).'
    return
  endif

! ---- start: alternate screen (the shell's scrollback is untouched), cursor hidden

  ! switch to the alternate screen, hide the cursor and paint the background
  call s_tty_size(rows, cols)
  call emit(c_esc//'[?1049h'//p_base//c_esc//'[2J'//c_esc//'[?25l')
  ! start on today in the calendar and read the tasks
  call ftsk_today(today)
  cal_day = ftsk_date2num(today)
  call s_reload(0_i4)

! ---- main loop: draw, wait for a key, act

  do
    call s_draw()
    key = f_wait_key()
    message = ''
    if (key .eq. k_eof .or. key .eq. 3 .or. key .eq. iachar('q')) exit
    call s_handle_key(key)
  enddo

! ---- leave: normal screen, cursor back, terminal settings back

  ! leave the alternate screen and give the terminal back
  call emit(c_reset//c_esc//'[?25h'//c_esc//'[?1049l')
  call s_tty_restore()

end subroutine s_run_tui


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_wait_key() result(key)

! ==== Description
!! Waits for a key. While idle it looks once a second for a changed window size or a new
!! day (so that "today" stays right if the window is left open); either returns k_resize,
!! which makes the caller redraw.

! ==== Declarations
  integer     :: key                      !! key pressed
  integer     :: idle, new_rows, new_cols !! idle ticks, new terminal size
  integer(i4) :: today(3)                 !! today

! ==== Instructions
  idle = 0
  do
    key = f_tty_key()
    if (key .ne. k_none) return
    idle = idle + 1
    if (modulo(idle, 10) .eq. 0) then
      call s_tty_size(new_rows, new_cols)
      call ftsk_today(today)
      if (new_rows .ne. rows .or. new_cols .ne. cols .or. ftsk_date2num(today) .ne. drawn_day) then
        rows = new_rows
        cols = new_cols
        key = k_resize
        return
      endif
    endif
  enddo

end function f_wait_key


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_handle_key(key)

! ==== Description
!! Turns a key into movement or an action.

! ==== Declarations
  integer    , intent(in) :: key      !! key pressed
  integer                 :: n, page  !! number of rows shown, rows per page
  integer(i4)             :: today(3) !! today

! ==== Instructions
  n = size(view)
  if (tab .eq. t_conf) n = f_conf_items()
  page = max(1, f_list_height() - 1)

! ---- the other tabs only allow some actions

  ! keys that a tab refuses are answered with a message
  select case (tab)
  case (t_cal)
    ! view only: the date moves, nothing is changed
    select case (key)
    case (iachar('n'), iachar('m'), iachar(' '), iachar('x'), iachar('s'), iachar('d'), k_delete, 48:51)
      message = 'Not available in this tab.'
      return
    case (iachar('k'), k_down)
      ! k = next date, j = previous date (the other way round than in the lists)
      call s_cal_move(cal_day + 1)
      return
    case (iachar('j'), k_up)
      call s_cal_move(cal_day - 1)
      return
    case (iachar('b'))
      call s_cal_move(ftsk_date2num(ftsk_add_months(ftsk_num2date(cal_day), 1_i4)))
      return
    case (iachar('v'))
      call s_cal_move(ftsk_date2num(ftsk_add_months(ftsk_num2date(cal_day), -1_i4)))
      return
    case (iachar('g'))
      call ftsk_today(today)
      call s_cal_move(ftsk_date2num(today))
      return
    end select
  case (t_arch)
    select case (key)
    case (iachar('n'), iachar('m'), iachar(' '), iachar('x'), iachar('s'), 48:51)
      message = 'Not in the archive. [h] goes back to the tasks.'
      return
    end select
  case (t_conf, t_info)
    select case (key)
    case (iachar('n'), iachar(' '), iachar('x'), iachar('s'), iachar('f'), iachar('d'), k_delete, 48:51)
      message = 'Not available in this tab.'
      return
    case (iachar('m'))
      if (tab .eq. t_info) then
        message = 'Nothing to modify in this tab.'
        return
      endif
    end select
  end select

  ! keys that work in every tab, or in the tab that is open
  select case (key)

  ! ---- tabs
  case (iachar('h'), k_left)
    if (tab .gt. 1) call s_switch_tab(tab - 1)
  case (iachar('l'), k_right)
    if (tab .lt. n_tabs) call s_switch_tab(tab + 1)

  ! ---- movement
  case (iachar('j'), k_down)
    sel = min(sel + 1, max(n, 1))
  case (iachar('k'), k_up)
    sel = max(sel - 1, 1)
  case (iachar('g'), k_home)
    sel = 1
  case (iachar('G'), k_end)
    sel = max(n, 1)
  case (k_pgdn)
    sel = min(sel + page, max(n, 1))
  case (k_pgup)
    sel = max(sel - page, 1)

  ! ---- actions
  case (k_enter)
    if (tab .eq. t_conf) call action_config()
  case (iachar('n'))
    call action_new()
  case (iachar('m'))
    if (tab .eq. t_conf) then
      call action_config()
    elseif (n .gt. 0) then
      call action_modify()
    endif
  case (iachar(' '), iachar('x'))
    if (n .gt. 0) call action_finish()
  case (iachar('d'), k_delete)
    if (n .gt. 0) call action_delete()
  case (iachar('0'), iachar('1'), iachar('2'), iachar('3'))
    if (n .gt. 0) call action_priority(key - iachar('0'))
  case (iachar('s'))
    call action_sort()
  case (iachar('c'))
    if (tab .eq. t_arch) then
      call action_clear()
    else
      message = 'Not available in this tab.'
    endif
  case (iachar('f'))
    call action_filter()
  case (iachar('r'))
    call s_reload(0_i4)
    message = 'Reloaded.'
  end select

end subroutine s_handle_key


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_new()

! ==== Description
!! [n] Asks for a task line and creates the task.

! ==== Declarations
  character(len=text_len) :: text   !! the line typed
  character(len=200)      :: msg    !! reason if the line is wrong
  integer(i4)             :: id     !! id of the new task
  integer                 :: status !! 0 = ok
  logical                 :: ok     !! accepted (not cancelled)?

! ==== Instructions

! ---- ask until the line is valid or the user cancels

  ! start with an empty line; ask again until the line is accepted
  text = ''
  prompt_hint = ' pr:1  sc:3  due:fri  tim:1400  prog:40  tag:work  re:1w  note:text'
  do
    call s_prompt('new> ', text, ok)
    if (.not. ok) return
    call ftsk_add_task(trim(text), id, status, msg)
    if (status .eq. 0) exit
    ! show why, and let the user fix the line
    message = msg
  enddo

! ---- show the new task

  ! show the list again with the new task selected
  call s_reload(id)
  message = 'Created task '//trim(f_int2str(id))//'.'

end subroutine action_new


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_modify()

! ==== Description
!! [m] Shows the selected task as a task line. Whatever the line says afterwards replaces its
!! name, pr, sc, due, tim, prog, tag, re and note.

! ==== Declarations
  type(ftsk_typ_task)     :: task   !! the task being changed
  character(len=text_len) :: text   !! the line typed
  character(len=200)      :: msg    !! reason if the line is wrong
  integer                 :: status !! 0 = ok
  logical                 :: ok     !! accepted (not cancelled)?

! ==== Instructions

! ---- ask until the line is valid or the user cancels

  ! edit the selected task as a line; ask again until it is accepted
  text = ftsk_task_line(view(sel))
  prompt_hint = ' pr:1  sc:3  due:fri  tim:1400  prog:40  tag:work  re:1w  note:text'
  do
    call s_prompt('modify> ', text, ok)
    if (.not. ok) return
    task = view(sel)
    call ftsk_apply_line(trim(text), task, status, msg)
    if (status .eq. 0) exit
    message = msg
  enddo

! ---- save

  ! store the task and keep it selected
  call ftsk_save_task(task)
  call s_reload(task%id)
  message = 'Updated task '//trim(f_int2str(task%id))//'.'

end subroutine action_modify


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_finish()

! ==== Description
!! [space] Finishes the selected task after a yes/no question (it is archived; a repeating
!! task comes back).

! ==== Declarations
  type(ftsk_typ_task) :: next    !! the next occurrence
  integer(i4)         :: next_id !! its id

! ==== Instructions
  if (.not. f_confirm('Finish "'//trim(view(sel)%name)//'"?')) return
  ! archive the task; a repeating task has a new due date
  call ftsk_finish_task(view(sel)%id, next_id)
  message = 'Finished "'//trim(view(sel)%name)//'" (archived).'
  if (next_id .gt. 0) then
    call s_reload(next_id)
    next = view(sel)
    message = trim(message)//' Repeats, due '//ftsk_date2str(next%date_d)//'.'
  else
    call s_reload(0_i4)
  endif

end subroutine action_finish


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_delete()

! ==== Description
!! [d] Deletes the selected task (open or archived, depending on the tab) after a yes/no
!! question.

! ==== Instructions
  if (.not. f_confirm('Delete "'//trim(view(sel)%name)//'"?')) return
  ! remove from the tasks or from the archive
  if (tab .eq. t_tasks) then
    call ftsk_delete_task(view(sel)%id)
  else
    call ftsk_delete_archived(view(sel)%id)
  endif
  message = 'Deleted.'
  call s_reload(0_i4)

end subroutine action_delete


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_clear()

! ==== Description
!! [c] in the archive tab: deletes every archived task (not only those shown by the
!! filter) after a yes/no question. No undo; the ids are free again.

! ==== Declarations
  integer :: n !! tasks deleted

! ==== Instructions
  if (size(arch_tasks) .eq. 0) then
    message = 'The archive is empty.'
    return
  endif
  if (.not. f_confirm('Delete all '//trim(f_int2str(int(size(arch_tasks), i4)))//&
                     & ' archived tasks for good?')) return
  ! delete every archived task
  call ftsk_clear_archive(n)
  call s_reload(0_i4)
  message = 'Deleted '//trim(f_int2str(int(n, i4)))//' archived tasks.'

end subroutine action_clear


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_confirm(question) result(yes)

! ==== Description
!! Shows the question with "yes/no [y/n]" on the message row and waits for one of
!! those keys. [esc] counts as no; other keys are ignored.

! ==== Declarations
  character(len=*), intent(in) :: question !! what is asked
  logical                      :: yes      !! answered yes?
  integer                      :: key      !! key pressed

! ==== Instructions
  yes = .false.
  do
    message = question//'  yes/no [y/n]'
    call s_draw()
    key = f_wait_key()
    if (key .eq. iachar('y')) then
      yes = .true.
      exit
    endif
    if (key .eq. iachar('n') .or. key .eq. k_escape .or. key .eq. k_eof) exit
  enddo
  message = ''

end function f_confirm


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_config()

! ==== Description
!! [m] or [enter] in the config tab: on the user directory it asks for a new task directory (a
!! full path) and switches to it (existing task files are not moved; an empty line cancels);
!! on a theme it makes that theme the current one and saves the choice.

! ==== Declarations
  character(len=text_len) :: text   !! the directory typed
  character(len=512)      :: dir    !! the current directory
  integer                 :: status !! 0 = ok
  logical                 :: ok     !! accepted (not cancelled)?

! ==== Instructions

! ---- a theme

  ! lines after the first are themes: apply the selected one
  if (sel .gt. 1) then
    call ftsk_set_theme(trim(themes(sel - 1)), status)
    if (status .ne. 0) then
      message = 'Could not load the theme '//trim(themes(sel - 1))//'.'
      return
    endif
    call s_pal_init()
    call s_reload(-1_i4)
    message = 'Theme '//trim(theme_now)//' applied.'
    return
  endif

! ---- the user directory: ask until it works or the user cancels

  ! the first line is the user directory: ask for a new path
  call ftsk_get_task_directory(dir)
  text = dir
  prompt_hint = ' full path starting with /  (letters, digits, space and . _ - only)'
  do
    call s_prompt('directory> ', text, ok)
    if (.not. ok .or. len_trim(text) .eq. 0) return
    call ftsk_set_task_directory(trim(text), status)
    if (status .eq. 0) exit
    message = 'Not a usable directory: it must be a full path starting with /.'
  enddo

! ---- use it

  ! read the tasks from the new directory
  call s_reload(0_i4)
  message = 'User directory changed. Existing task files are not moved.'

end subroutine action_config


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_priority(priority)

! ==== Description
!! [0-3] Sets the priority of the selected task (1 = highest, 0 = none).

! ==== Declarations
  integer            , intent(in) :: priority !! new priority
  type(ftsk_typ_task)             :: task     !! the task being changed

! ==== Instructions
  task = view(sel)
  task%priority = priority
  call ftsk_save_task(task)
  call s_reload(task%id)

end subroutine action_priority


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_sort()

! ==== Description
!! [s] Switches to the next sort order: due, pr, tag, score.

! ==== Declarations
  integer :: i !! position of the current order in the list

! ==== Instructions
  do i = 1, size(sort_order)
    if (trim(query%sort) .eq. trim(sort_order(i))) exit
  enddo
  ! next in the list, wrapping round
  query%sort = sort_order(modulo(i, size(sort_order)) + 1)
  call s_reload(0_i4)
  message = 'Sorted by '//trim(query%sort)//'.'

end subroutine action_sort


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine action_filter()

! ==== Description
!! [f] Asks for filter words (the same as `ftsk list`): tag:work, pr:1, due:today, overdue,
!! sort:due, or text to search for. An empty line or "none" clears the filter. It applies to both tabs
!! (the archive ignores the sort).

! ==== Declarations
  type(ftsk_typ_query)    :: new_query !! the query typed
  character(len=200)      :: msg       !! reason if the query is wrong
  character(len=text_len) :: text      !! the query typed
  integer                 :: status    !! 0 = ok
  logical                 :: ok        !! accepted (not cancelled)?

! ==== Instructions

! ---- ask until the query is valid or the user cancels

  ! edit the filter as a line; ask again until it can be parsed
  text = filter_line
  prompt_hint = ' pr:1  due:today  tag:work  sort:due  overdue  text  none (no filter)'
  do
    call s_prompt('filter> ', text, ok)
    if (.not. ok) return
    call ftsk_parse_query(trim(text), new_query, status, msg)
    if (status .eq. 0) exit
    message = msg
  enddo

! ---- apply it ("none" means no filter; the sort chosen with "s" is kept unless the query names one)

  ! the word none clears the filter; a missing sort keeps the current one
  if (ftsk_lower(trim(adjustl(text))) .eq. 'none') then
    text = ''
    call ftsk_parse_query('', new_query, status, msg)
  endif
  if (index(text, 'sort:') .eq. 0) new_query%sort = query%sort
  query = new_query
  filter_line = trim(text)
  sel = 1
  top = 1
  call s_reload(0_i4)

end subroutine action_filter


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_reload(want)

! ==== Description
!! Reads the tasks again and builds the list of the current tab (the filter applies to
!! the tasks, calendar and archive tabs; the archive is shown newest first; config and info
!! have no list). Selects task `want`: 0 = stay on the same task
!! (or on the same row if that task is gone), -1 = stay on the same row.

! ==== Declarations
  integer(i4)         , intent(in)  :: want        !! id to select
  type(ftsk_typ_query)              :: arch_query  !! the filter for the archive: no sort
  type(ftsk_typ_task) , allocatable :: reversed(:) !! the archive view the other way round
  integer(i4)                       :: id          !! id to select
  integer                           :: i, n        !! loop index, number of tasks

! ==== Instructions

! ---- which task to keep selected

  ! remember which task is selected so it stays selected
  id = want
  if (id .eq. 0 .and. allocated(view)) then
    if (sel .le. size(view) .and. sel .ge. 1) id = view(sel)%id
  endif

! ---- read and filter

  ! read both task files, then build the list of the open tab
  call ftsk_read_tasks(all_tasks)
  call ftsk_read_tasks(arch_tasks, archived=.true.)
  ! tasks are filtered; the calendar shows one day; the archive uses the filter but not the sort
  if (tab .eq. t_tasks) then
    call ftsk_query_tasks(all_tasks, query, view)
  elseif (tab .eq. t_cal) then
    call s_cal_view()
  elseif (tab .ge. t_conf) then
    ! config and info have no list of tasks; config lists the themes
    if (allocated(view)) deallocate(view)
    allocate(view(0))
    if (tab .eq. t_conf) then
      call ftsk_get_themes(themes)
      call ftsk_get_theme(theme_now)
    endif
  else
    ! reverse the archive list
    ! the archive shows the newest first
    arch_query = query
    arch_query%sort = 'none'
    call ftsk_query_tasks(arch_tasks, arch_query, view)
    n = size(view)
    allocate(reversed(n))
    do i = 1, n
      reversed(i) = view(n + 1 - i)
    enddo
    call move_alloc(reversed, view)
  endif

! ---- select

  ! select the remembered task again and keep the selection in range
  do i = 1, size(view)
    if (view(i)%id .eq. id) sel = i
  enddo
  sel = max(1, min(sel, max(size(view), 1)))
  if (tab .eq. t_conf) sel = max(1, min(sel, f_conf_items()))

end subroutine s_reload


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_switch_tab(new_tab)

! ==== Description
!! [h] [l] Changes the tab. Each tab remembers its selected row.

! ==== Declarations
  integer, intent(in) :: new_tab !! the tab to show

! ==== Instructions
  slot_sel(tab) = sel
  slot_top(tab) = top
  tab = new_tab
  sel = slot_sel(tab)
  top = slot_top(tab)
  call s_reload(-1_i4)

end subroutine s_switch_tab


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_cal_view()

! ==== Description
!! Builds what the calendar tab shows from the tasks already read: `view` holds the open
!! tasks due on the selected day, and `cal_has` says for each day of that month whether it has
!! any. Both are queries of the current filter with a due date added (`due:2026-12-24`,
!! see `ftsk_qry`), so the filter applies; a `due:` word in the filter is replaced by the day.

! ==== Declarations
  type(ftsk_typ_query)              :: day_query !! the filter with a day
  type(ftsk_typ_task) , allocatable :: found(:)  !! the tasks of one day
  integer(i4)                       :: date(3)   !! the selected date
  integer                           :: d         !! day of the month

! ==== Instructions

! ---- the selected day

  ! tasks due on the selected day
  date = ftsk_num2date(cal_day)
  day_query = query
  day_query%due = 'date'
  day_query%date_d = date
  call ftsk_query_tasks(all_tasks, day_query, view)

! ---- every day of the month: tasks or not

  ! mark the days of the month that have tasks
  cal_has = .false.
  do d = 1, ftsk_days_in_month(date(1), date(2))
    day_query%date_d = [date(1), date(2), int(d, i4)]
    call ftsk_query_tasks(all_tasks, day_query, found)
    cal_has(d) = size(found) .gt. 0
  enddo

end subroutine s_cal_view


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_cal_move(new_day)

! ==== Description
!! Selects another date in the calendar (a day number). Moving past the end of a month
!! simply lands in the next one.

! ==== Declarations
  integer(i4), intent(in) :: new_day !! day number to select

! ==== Instructions
  cal_day = new_day
  call s_cal_view()

end subroutine s_cal_move


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_cal_row(w, today_number) result(row)

! ==== Description
!! Week w (1 = the week with the 1st) of the month grid of the selected date, `cols` wide.
!! Weeks start on Monday and each day takes four characters. Days with tasks are yellow, today
!! has the background of the column headings and the selected date that of the title bar (it
!! wins if both are the same day).

! ==== Declarations
  integer         , intent(in)  :: w                        !! week of the month
  integer(i4)     , intent(in)  :: today_number             !! day number of today
  character(len=:), allocatable :: row                      !! the row
  character(len=:), allocatable :: bg, fg                   !! background and text colour of a day
  character(len=4)              :: cell                     !! one day
  integer(i4)                   :: date(3)                  !! the selected date
  integer                       :: first, ndays, d, c, used !! weekday of the 1st, days in the month, day, column, columns used

! ==== Instructions
  date = ftsk_num2date(cal_day)
  first = ftsk_weekday(ftsk_date2num([date(1), date(2), 1_i4]))
  ndays = ftsk_days_in_month(date(1), date(2))
  ! one cell of four characters per weekday
  row = '  '
  used = 2
  do c = 1, 7
    if (used + 4 .gt. cols) exit
    d = (w - 1)*7 + c - first + 1
    if (d .lt. 1 .or. d .gt. ndays) then
      ! before the 1st or after the last day
      row = row//'    '
    else
      ! a day with tasks is yellow, today has the heading background, the selected day the title one
      write(cell,'(1X,I2,1X)') d
      bg = ''
      fg = p_fg
      if (cal_has(d)) fg = p_yellow
      if (ftsk_date2num([date(1), date(2), int(d, i4)]) .eq. today_number) bg = p_bg_head
      if (int(d, i4) .eq. date(3)) bg = p_bg_title
      row = row//bg//fg//cell//p_base
    endif
    used = used + 4
  enddo
  ! fill the line to the width of the terminal
  row = row//repeat(' ', max(cols - used, 0))

end function f_cal_row


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_prompt(prompt, text, ok)

! ==== Description
!! Line editor on the last row (the words in prompt_hint and the keys are shown above, messages above those). Enter accepts
!! (ok = true), Esc cancels. Keys: left, right, home/end (or Ctrl-A/Ctrl-E), backspace,
!! delete, Ctrl-U clears the line.

! ==== Declarations
  character(len=*)       , intent(in)    :: prompt      !! text before the input
  character(len=*)       , intent(inout) :: text        !! the line (given and returned)
  logical                , intent(out)   :: ok          !! accepted?
  character(len=text_len)                :: buf         !! the line being edited
  integer                                :: n, cur, key !! length, cursor position, key

! ==== Instructions
  buf = text
  n = min(len_trim(text), len(buf) - 1)
  cur = n
  do
    ! draw the line and wait for a key
    call s_draw(prompt, buf(1:n), cur)
    key = f_wait_key()
    message = ''
    select case (key)

    ! ---- accept or cancel
    case (k_enter, 10)
      text = buf(1:n)
      ok = .true.
      return
    case (k_escape, 3, k_eof)
      ok = .false.
      return

    ! ---- cursor
    case (k_left)
      cur = max(cur - 1, 0)
    case (k_right)
      cur = min(cur + 1, n)
    case (k_home, 1)
      cur = 0
    case (k_end, 5)
      cur = n

    ! ---- delete
    case (k_backspace, 8)
      if (cur .gt. 0) then
        buf(cur:n-1) = buf(cur+1:n)
        cur = cur - 1
        n = n - 1
      endif
    case (k_delete)
      if (cur .lt. n) then
        buf(cur+1:n-1) = buf(cur+2:n)
        n = n - 1
      endif
    case (21)
      n = 0
      cur = 0

    ! ---- printable characters, including the bytes of UTF-8 text
    case default
      if (key .ge. 32 .and. key .le. 255 .and. key .ne. k_backspace .and. n .lt. len(buf) - 1) then
        buf(cur+2:n+1) = buf(cur+1:n)
        buf(cur+1:cur+1) = achar(key)
        cur = cur + 1
        n = n + 1
      endif
    end select
  enddo

end subroutine s_prompt


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_detail_height() result(h)

! ==== Description
!! Number of lines for the details block (task tabs only). All `detail_rows` lines are
!! shown (and the keys at the bottom always are); on a short terminal the list keeps
!! `min_list_rows` rows and the details lose their last lines (created, note, ...) instead.
!! 0 only on a terminal with hardly any rows, and in the config and info tabs.

! ==== Declarations
  integer :: h !! lines for the details

! ==== Instructions
  h = 0
  if (.not. f_is_task_tab()) return
  ! rows - (banner, title, headings, details rule, keys rule, two help lines, message, prompt) - list rows
  h = max(0, min(detail_rows, rows - 9 - min_list_rows))

end function f_detail_height


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_is_task_tab() result(yes)

! ==== Description
!! True in the tabs that list tasks with a details block: tasks and archive.

! ==== Declarations
  logical :: yes !! a task tab?

! ==== Instructions
  yes = tab .eq. t_tasks .or. tab .eq. t_arch

end function f_is_task_tab


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_cal_height() result(h)

! ==== Description
!! Rows of the month grid in the calendar tab (0 in the others). Six weeks are always
!! reserved, so that the screen does not jump from month to month; a short terminal
!! shows fewer, always including the week of the selected date, and keeps two rows for the tasks.

! ==== Declarations
  integer :: h !! rows for the grid

! ==== Instructions
  h = 0
  if (tab .ne. t_cal) return
  h = max(1, min(6, rows - 12))

end function f_cal_height


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_keys_rule() result(yes)

! ==== Description
!! True if the rule above the help lines is drawn: always with a details block, and in the
!! config and info tabs unless the terminal is tiny.

! ==== Declarations
  logical :: yes !! draw the rule?

! ==== Instructions
  yes = f_detail_height() .gt. 0 .or. (.not. f_is_task_tab() .and. rows .ge. 10)

end function f_keys_rule


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_list_height() result(h)

! ==== Description
!! Number of rows for tasks (or for the text of the config and info tabs): what is left
!! after the banner, the title, the headings, the two key lines, the message and prompt rows and the rules
!! (the one above the keys, and the one above the details if there is a details block).

! ==== Declarations
  integer :: h  !! rows for tasks
  integer :: nd !! lines for the details

! ==== Instructions
  nd = f_detail_height()
  h = rows - 7
  if (f_keys_rule()) h = h - 1
  if (nd .gt. 0) h = h - nd - 1
  ! the calendar: the grid, the rule and the column headings above the list
  if (tab .eq. t_cal) h = h - f_cal_height() - 2
  ! the config and info tabs have no column headings, so one more row for the text
  if (tab .ge. t_conf) h = h + 1
  h = max(h, 1)

end function f_list_height


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_draw(prompt, text, cursor)

! ==== Description
!! Draws the whole screen: built as one string and written at once. From top to bottom: the
!! banner with the tabs, the title bar (date, counts, sort, filter and the scroll position),
!! the column headings, the task list (or the config or info text), a rule, the details of
!! the selected task (one field per line), a rule, the two help lines, the message row and the prompt row.
!! With `prompt` the last row holds the input line (the cursor is shown at `cursor`) and
!! the help lines show what can be typed and how to leave; messages stay in the row above it. Every part sets its own text and
!! background colour (the palette in ftsk_con).

! ==== Declarations
  character(len=*)  , intent(in), optional :: prompt, text                      !! input line: prompt and text
  integer           , intent(in), optional :: cursor                            !! cursor position in the text
  character(len=:)  , allocatable          :: frame, line                       !! the screen, one line
  character(len=:)  , allocatable          :: tabs, tabs_plain, rest            !! tabs (coloured and plain), plain title text
  character(len=100)                       :: counts                            !! counts for the title
  character(len=:)  , allocatable          :: pos                               !! position in the list
  integer(i4)                              :: today(3), today_number            !! today
  integer                                  :: n, list_h, nd, prompt_row         !! tasks shown, list rows, detail lines, prompt row
  integer                                  :: i, r, noverdue, shift, room, used !! loop indices, counts, input scroll, columns used
  integer                                  :: lt, g, w, first                   !! first list row, grid rows, week, weekday
  integer(i4)                              :: date(3)                           !! the date selected in the calendar
  logical                                  :: filtered                          !! is a filter active?

! ==== Instructions

! ---- today and sizes

  ! a new day moves the date of the title bar and the calendar
  call ftsk_today(today)
  today_number = ftsk_date2num(today)
  drawn_day = today_number
  ! heights of the blocks and the first list line of the screen
  n = size(view)
  list_h = f_list_height()
  nd = f_detail_height()
  g = f_cal_height()
  lt = 4
  if (tab .eq. t_cal) lt = 6 + g
  ! the config and info tabs have no column headings: the text starts in row 3
  if (tab .ge. t_conf) lt = 3
  ! scroll the list so that the selected line is in view
  if (sel .lt. top) top = sel
  if (sel .gt. top + list_h - 1) top = sel - list_h + 1
  top = max(top, 1)

! ---- banner (row 1): the tabs, a bar, then the name (left out if it does not fit)

  ! the selected tab has the background of the title bar below it, so it looks attached to it
  tabs = ''
  tabs_plain = ''
  do i = 1, n_tabs
    tabs_plain = tabs_plain//' '//trim(tab_name(i))//' '
    if (i .eq. tab) then
      tabs = tabs//p_bg_title//c_bold//' '//trim(tab_name(i))//' '//c_reset//p_bg_banner//p_fg
    else
      tabs = tabs//' '//trim(tab_name(i))//' '
    endif
  enddo
  ! banner: tabs on the left and the title on the right
  room = cols - len(tabs_plain)
  frame = p_base//f_goto(1, 1)//p_bg_banner//p_fg
  if (room .lt. 0) then
    ! hardly any width: plain tabs, cut
    frame = frame//f_fit(tabs_plain, cols)
  elseif (room .ge. len(app_title) + 2) then
    frame = frame//tabs//'| '//c_bold//app_title//c_reset//p_bg_banner//p_fg//repeat(' ', room - len(app_title) - 2)
  else
    frame = frame//tabs//repeat(' ', room)
  endif
  frame = frame//c_reset//p_base

! ---- title bar (row 2): date, counts, sort, filter, and the position in the list. The
!      "overdue" count and an active filter are highlighted.

  ! count the overdue tasks for the title bar
  noverdue = 0
  do i = 1, size(all_tasks)
    if (ftsk_is_overdue(all_tasks(i), today_number)) noverdue = noverdue + 1
  enddo
  ! position of the selection on the right of the title bar
  filtered = len_trim(filter_line) .gt. 0
  if (f_is_task_tab()) then
    write(counts,'(I0,A,I0,A)') min(sel, n), '/', n, ' '
    pos = ' '//trim(counts)
  else
    pos = ' '
  endif
  ! title bar: date, counts of the tab, sort and filter
  room = max(cols - len(pos), 0)
  line = ''
  used = 0
  ! the weekday is left out when there is no room for it; a cut title ends in "~"
  rest = '  '//ftsk_date2str(today)
  if (len(rest) + 6 .le. room) rest = '  '//ftsk_num2abb(today_number)//' '//ftsk_date2str(today)
  call s_add_seg(line, used, room, rest, '')
  if (tab .eq. t_tasks) then
    write(counts,'(A,I0)') '  open ', size(all_tasks)
    call s_add_seg(line, used, room, trim(counts), '')
    call s_add_seg(line, used, room, '  ', '')
    write(counts,'(A,I0)') 'overdue ', noverdue
    if (noverdue .gt. 0) then
      call s_add_seg(line, used, room, trim(counts), p_red)
    else
      call s_add_seg(line, used, room, trim(counts), '')
    endif
    call s_add_seg(line, used, room, '  sort:'//trim(query%sort), '')
  elseif (tab .eq. t_cal) then
    date = ftsk_num2date(cal_day)
    call s_add_seg(line, used, room, '  '//trim(month_name(date(2)))//' '//f_int2str(date(1)), '')
  elseif (tab .eq. t_arch) then
    write(counts,'(A,I0)') '  archived ', size(arch_tasks)
    call s_add_seg(line, used, room, trim(counts), '')
  elseif (tab .eq. t_conf) then
    call s_add_seg(line, used, room, '  Settings', '')
  else
    call s_add_seg(line, used, room, '  Info', '')
  endif
  if (tab .le. t_arch) then
    call s_add_seg(line, used, room, '  ', '')
    if (filtered) then
      call s_add_seg(line, used, room, 'filter:'//trim(filter_line), p_yellow)
    else
      call s_add_seg(line, used, room, 'filter:none', '')
    endif
  endif
  line = line//repeat(' ', max(room - used, 0))
  frame = frame//f_goto(2, 1)//p_bg_title//p_fg//line//pos//c_reset//p_base

! ---- column headings (row 3)

  select case (tab)
  case (t_tasks)
    ! column headings of the tab
    line = ftsk_row_header()
  case (t_cal)
    line = '   Mo  Tu  We  Th  Fr  Sa  Su'
  case (t_arch)
    line = ftsk_archive_header()
  case default
    ! no column headings in the config and info tabs: their text starts in row 3
    line = ''
  end select
  if (tab .le. t_arch) frame = frame//f_goto(3, 1)//p_bg_head//p_fg//c_bold//f_fit(line, cols)//c_reset//p_base

! ---- calendar: the month grid, then a rule and the headings of the day's tasks

  ! calendar: the week rows, then the rule and headings of the day list
  if (tab .eq. t_cal) then
    first = ftsk_weekday(ftsk_date2num([date(1), date(2), 1_i4]))
    ! a short terminal shows the weeks that end with the selected one
    w = max((first - 1 + date(3) - 1) / 7 + 1 - g, 0)
    do i = 1, g
      frame = frame//f_goto(3 + i, 1)//f_cal_row(w + i, today_number)
    enddo
    write(counts,'(I0)') n
    line = ftsk_num2abb(cal_day)//' '//ftsk_date2str(date)//': '//trim(counts)//' open'
    if (n .gt. list_h) then
      write(counts,'(I0)') list_h
      line = line//' (first '//trim(counts)//' shown)'
    endif
    frame = frame//f_goto(4 + g, 1)//p_rule//f_rule(line, cols)//p_base
    frame = frame//f_goto(5 + g, 1)//p_bg_head//p_fg//c_bold//f_fit(ftsk_row_header(), cols)//c_reset//p_base
  endif

! ---- task list: the selected row on a fainter background, the others in colour

  ! list lines: the selected one is highlighted; an empty list shows a hint
  do i = 1, list_h
    frame = frame//f_goto(lt - 1 + i, 1)
    if (tab .ge. t_conf) then
      frame = frame//f_text_line(i)
      cycle
    endif
    r = top + i - 1
    if (tab .eq. t_cal) r = i
    if (r .le. n) then
      if (r .eq. sel .and. tab .ne. t_cal) then
        frame = frame//p_bg_sel//p_fg//f_row(view(r), today_number, p_bg_sel//p_fg)//c_reset//p_base
      else
        frame = frame//f_row(view(r), today_number, p_base)
      endif
    elseif (n .eq. 0 .and. i .eq. 1) then
      if (tab .eq. t_tasks) then
        frame = frame//p_dim//f_fit('  No tasks here. Press [n] for a new one.', cols)//p_base
      elseif (tab .eq. t_cal) then
        frame = frame//p_dim//f_fit('  No open tasks due on this day.', cols)//p_base
      else
        frame = frame//p_dim//f_fit('  No archived tasks here.', cols)//p_base
      endif
    else
      frame = frame//f_fit('', cols)
    endif
  enddo

! ---- details of the selected task, between two rules

  ! details of the selected task
  if (nd .gt. 0) then
    frame = frame//f_goto(lt + list_h, 1)//p_rule//f_rule('details', cols)//p_base
    do i = 1, nd
      line = f_fit('', cols)
      if (n .gt. 0) line = f_detail_line(view(sel), i, cols, today_number)
      frame = frame//f_goto(lt + list_h + i, 1)//line
    enddo
  endif
  ! help lines above the prompt row, or the prompt itself while typing
  if (f_keys_rule()) frame = frame//f_goto(rows - 4, 1)//p_rule//f_rule('keys', cols)//p_base

! ---- two help lines, then two rows: the message (slate background) and the prompt (title
!      bar background) at the very bottom

  prompt_row = rows
  if (present(prompt)) then
    ! what can be typed, and how to leave
    frame = frame//f_goto(rows - 3, 1)//f_keys(trim(prompt_hint), cols)
    frame = frame//f_goto(rows - 2, 1)//f_keys(' accept [enter] -- cancel [esc]', cols)
    ! the input line; a long line scrolls so that the cursor stays in view
    room = max(cols - 1 - len(prompt), 1)
    shift = max(cursor - room, 0)
    frame = frame//f_goto(prompt_row, 1)//p_bg_title//p_orange//prompt//p_fg// &
            f_fit(text(shift+1:), cols - len(prompt))//p_base
  else
    select case (tab)
    case (t_tasks)
      frame = frame//f_goto(rows - 3, 1)// &
              f_keys(' finish [space] -- new [n] -- modify [m] -- delete [d] -- priority [0-3]', cols)// &
              f_goto(rows - 2, 1)// &
              f_keys(' filter [f] -- sort [s] -- reload [r] -- move [j/k] -- tabs [h/l] -- quit [q]', cols)
    case (t_cal)
      frame = frame//f_goto(rows - 3, 1)//f_keys(' move [j/k] -- month [v/b] -- today [g] -- filter [f]', cols)// &
              f_goto(rows - 2, 1)//f_keys(' reload [r] -- tabs [h/l] -- quit [q]', cols)
    case (t_arch)
      frame = frame//f_goto(rows - 3, 1)//f_keys(' delete [d] -- clear [c] -- filter [f] -- reload [r]', cols)// &
              f_goto(rows - 2, 1)//f_keys(' move [j/k] -- tabs [h/l] -- quit [q]', cols)
    case (t_conf)
      frame = frame//f_goto(rows - 3, 1)//f_keys(' change [m/enter] -- reload [r]', cols)// &
              f_goto(rows - 2, 1)//f_keys(' move [j/k] -- tabs [h/l] -- quit [q]', cols)
    case default
      frame = frame//f_goto(rows - 3, 1)//f_fit('', cols)// &
              f_goto(rows - 2, 1)//f_keys(' tabs [h/l] -- quit [q]', cols)
    end select
    frame = frame//f_goto(prompt_row, 1)//p_bg_title//f_fit('', cols)//p_base//c_esc//'[?25l'
  endif
  ! the message (a refusal, feedback, a question) is always above the prompt row
  frame = frame//f_goto(rows - 1, 1)//p_yellow//f_fit(' '//trim(message), cols)//p_base
  ! with a prompt open the cursor goes last, back into the input line (drawing the message moved it)
  if (present(prompt)) frame = frame//f_goto(prompt_row, len(prompt) + cursor - shift + 1)//c_esc//'[?25h'
  ! the whole screen goes out in one write
  call emit(frame)

end subroutine s_draw


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_add_seg(line, used, width, text, style)

! ==== Description
!! Appends text to the title bar in the given colour (none if blank), as far as `width`
!! allows; a text that is cut ends in "~". `used` counts the visible characters. After a
!! coloured text the colours of the title bar come back.

! ==== Declarations
  character(len=:), allocatable, intent(inout) :: line        !! the line so far
  integer         , intent(inout)              :: used        !! visible characters so far
  integer         , intent(in)                 :: width       !! width of the line
  character(len=*), intent(in)                 :: text, style !! text and its colour
  character(len=:), allocatable                :: cut         !! the text that fits
  integer                                      :: room        !! characters left

! ==== Instructions
  room = width - used
  if (room .le. 0) return
  cut = text
  if (len(text) .gt. room) cut = text(1:room-1)//'~'
  if (len(style) .gt. 0) then
    line = line//style//cut//c_reset//p_bg_title//p_fg
  else
    line = line//cut
  endif
  used = used + len(cut)

end subroutine s_add_seg


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_conf_items() result(n)

! ==== Description
!! Number of rows of the config tab that can be selected: the user directory and the themes
!! (as many as fit on the screen).

! ==== Declarations
  integer :: n !! number of selectable rows

! ==== Instructions
  n = 1
  if (allocated(themes)) n = min(1 + size(themes), max(1, f_list_height() - 3))

end function f_conf_items


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_conf_line(i) result(out)

! ==== Description
!! Line i of the config tab, exactly `cols` wide: the heading "User Directory" and the path
!! (selectable), an empty line, the heading "Themes" and one line per theme with a * at the
!! theme in use. The selected row has the fainter background.

! ==== Declarations
  integer           , intent(in)  :: i    !! line number
  character(len=:)  , allocatable :: out  !! the line
  character(len=:)  , allocatable :: base !! colours of the row
  character(len=512)              :: dir  !! task directory
  integer                         :: item !! selectable row shown on this line (0 = none)

! ==== Instructions

! ---- which row is this

  ! map the screen line to a selectable item (directory = 1, themes after it)
  item = 0
  if (i .eq. 2) item = 1
  if (i .ge. 5) item = i - 3
  if (item .gt. f_conf_items()) item = 0
  ! the selected item is highlighted
  base = p_base
  if (item .gt. 0 .and. item .eq. sel) base = p_bg_sel//p_fg

! ---- the lines

  ! headings, the directory and the themes; the theme in use is marked with *
  if (i .eq. 1) then
    out = p_bg_head//p_fg//c_bold//f_fit('  User Directory', cols)//c_reset//p_base
  elseif (i .eq. 2) then
    call ftsk_get_task_directory(dir)
    out = base//f_fit('    '//trim(dir), cols)//c_reset//p_base
  elseif (i .eq. 4) then
    out = p_bg_head//p_fg//c_bold//f_fit('  Themes', cols)//c_reset//p_base
  elseif (item .gt. 0) then
    if (trim(themes(item - 1)) .eq. trim(theme_now)) then
      out = base//p_yellow//f_fit('  * ', min(4, cols))//base//f_fit(trim(themes(item - 1)), max(cols - 4, 0))//c_reset//p_base
    else
      out = base//f_fit('    '//trim(themes(item - 1)), cols)//c_reset//p_base
    endif
  else
    out = f_fit('', cols)
  endif

end function f_conf_line


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_text_line(i) result(out)

! ==== Description
!! Line i of the text area of the config tab (see f_conf_line) or
!! the info tab (what the program is, the author, the code and the licence, then the cheat sheet
!! of the task line keywords), exactly `cols` wide, with the labels in cyan.

! ==== Declarations
  integer         , intent(in)  :: i          !! line number
  character(len=:), allocatable :: out        !! the line
  character(len=:), allocatable :: label, val !! label and text of the line

! ==== Instructions
  label = ''
  val = ''
  if (tab .eq. t_conf) then
    out = f_conf_line(i)
    return
  else
    select case (i)
    case (1); out = p_bg_head//p_fg//c_bold//f_fit('  About FTSK', cols)//c_reset//p_base; return
    case (2); label = 'About:   '; val = about_ftsk
    case (3); label = 'Author:  '; val = about_author
    case (4); label = 'Code:    '; val = about_code
    case (5); label = 'Licence: '; val = about_licence
    end select
  endif
  ! the cheat sheet: a heading from line 7, then a plain header and the keyword lines
  if (len(label) .eq. 0 .and. i .ge. 7 .and. i .le. 19) then
    if (i .eq. 7) then
      out = p_bg_head//p_fg//c_bold//f_fit('  Cheat Sheet', cols)//c_reset//p_base
    elseif (i .eq. 8) then
      out = c_bold//f_fit(trim(sheet(1)), cols)//c_reset//p_base
    else
      ! the keyword in cyan, the rest in the normal colour
      out = p_cyan//f_fit(sheet(i - 7)(1:10), min(10, cols))//p_base//f_fit(trim(sheet(i - 7)(11:)), max(cols - 10, 0))
    endif
    return
  endif

  ! lines past the last label are empty
  if (len(label) .eq. 0) then
    out = f_fit('', cols)
    return
  endif
  ! label in cyan, value in the normal colour
  out = f_fit('  '//label, min(len(label) + 2, cols))
  out = p_cyan//out//p_base//f_fit(val, max(cols - len(label) - 2, 0))

end function f_text_line


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_row(task, today_number, base) result(row)

! ==== Description
!! One list row of the current tab (open task or archived task), `cols` wide. The calendar
!! shows open tasks in the same format as the tasks tab.

! ==== Declarations
  type(ftsk_typ_task), intent(in)  :: task         !! the task
  integer(i4)        , intent(in)  :: today_number !! day number of today
  character(len=*)   , intent(in)  :: base         !! text and background colour of the row
  character(len=:)   , allocatable :: row          !! the row

! ==== Instructions
  if (tab .ne. t_arch) then
    row = ftsk_task_row(task, today_number, .true., cols, base, .true.)
  else
    row = ftsk_archive_row(task, .true., cols, base, .true.)
  endif

end function f_row


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_keys(text, width) result(out)

! ==== Description
!! Help text cut or padded to exactly `width` characters, dim, with the keys in square
!! brackets, such as [space], in another colour.

! ==== Declarations
  character(len=*), intent(in)  :: text   !! the help text
  integer         , intent(in)  :: width  !! wanted width
  character(len=:), allocatable :: out    !! coloured text
  character(len=:), allocatable :: fitted !! the text at its width
  integer                       :: i      !! loop index

! ==== Instructions
  fitted = f_fit(text, width)
  out = p_dim
  do i = 1, len(fitted)
    select case (fitted(i:i))
    case ('[')
      out = out//p_orange//'['
    case (']')
      out = out//']'//p_dim
    case default
      out = out//fitted(i:i)
    end select
  enddo
  out = out//p_base

end function f_keys


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_detail_line(task, k, width, today_number) result(line)

! ==== Description
!! Line k of the details block, padded to exactly `width` visible characters: one field per
!! line, labelled (in cyan) with the same words as the column headings and the task-line
!! keywords, in this order: task, id, priority, scope, due (with the time, if any, and the word for it),
!! progress (finished, in the archive), repeat, tag, created and note. What does not fit is cut off.

! ==== Declarations
  type(ftsk_typ_task), intent(in)  :: task         !! the task
  integer            , intent(in)  :: k            !! line number (1 to detail_rows; lines after the last field stay empty)
  integer            , intent(in)  :: width        !! width of the line
  integer(i4)        , intent(in)  :: today_number !! day number of today
  character(len=:)   , allocatable :: line         !! the line
  character(len=:)   , allocatable :: val, label   !! the value, a due-date word
  integer                          :: used, i      !! visible characters so far, loop index

! ==== Instructions
  line = ' '
  used = 1
  val = '-'
  select case (k)

  ! ---- name, id, priority
  case (1)
    call s_add_part(line, used, width, 'task:    ', trim(task%name))
  case (2)
    call s_add_part(line, used, width, 'id:      ', f_int2str(task%id))
  case (3)
    if (task%priority .gt. 0) val = f_int2str(int(task%priority, i4))
    call s_add_part(line, used, width, 'priority:', val)
  case (4)
    if (task%scope .gt. 0) val = f_int2str(int(task%scope, i4))
    call s_add_part(line, used, width, 'scope:   ', val)

  ! ---- due date (with the word for it, e.g. "2026-12-18 (tomorrow)") and progress
  case (5)
    if (ftsk_date2key(task%date_d) .ne. 0) then
      val = ftsk_date2str(task%date_d)
      label = trim(ftsk_due_label(task, today_number))
      if (label .ne. val) val = val//' ('//label//')'
      ! the time of day, if there is one: "2026-12-18 1400 (tomorrow)"
      if (task%time .ge. 0) val = ftsk_date2str(task%date_d)//' '//ftsk_time2str(task%time)// &
                                  trim(val(len(ftsk_date2str(task%date_d))+1:))
    endif
    call s_add_part(line, used, width, 'due:     ', val)
  case (6)
    if (tab .eq. t_arch) then
      if (ftsk_date2key(task%date_f) .ne. 0) val = ftsk_date2str(task%date_f)
      call s_add_part(line, used, width, 'finished:', val)
    else
      call s_add_part(line, used, width, 'progress:', f_int2str(int(task%progress, i4))//'%')
    endif

  ! ---- repeat, tags, created
  case (7)
    if (len_trim(task%repeat) .gt. 0) val = trim(task%repeat)
    call s_add_part(line, used, width, 'repeat:  ', val)
  case (8)
    val = ''
    do i = 1, c_max_tag
      if (len_trim(task%tags(i)) .eq. 0) cycle
      if (len(val) .gt. 0) val = val//', '
      val = val//trim(task%tags(i))
    enddo
    if (len(val) .eq. 0) val = '-'
    call s_add_part(line, used, width, 'tag:     ', val)
  case (9)
    if (ftsk_date2key(task%date_i) .ne. 0) val = ftsk_date2str(task%date_i)
    call s_add_part(line, used, width, 'created: ', val)

  ! ---- note
  case (10)
    val = trim(task%note)
    if (len(val) .eq. 0) val = '-'
    do i = 1, len(val)
      ! show a note with line breaks on one line
      if (val(i:i) .eq. achar(10)) val(i:i) = ' '
    enddo
    call s_add_part(line, used, width, 'note:    ', val)

  end select

! ---- pad to the full width

  if (used .lt. width) line = line//repeat(' ', width - used)

end function f_detail_line


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_add_part(line, used, width, label, val)

! ==== Description
!! Appends "label val" to a details line (the label in cyan) followed by three spaces, as
!! far as the width allows. `used` counts the visible characters, so that the escape
!! sequences of the colour do not count.

! ==== Declarations
  character(len=:), allocatable, intent(inout) :: line       !! the line so far
  integer         , intent(inout)              :: used       !! visible characters so far
  integer         , intent(in)                 :: width      !! width of the line
  character(len=*), intent(in)                 :: label, val !! label and value
  integer                                      :: room, n    !! characters left, characters taken

! ==== Instructions
  room = width - used
  if (room .le. 0) return

  ! label (cut if there is hardly any room)
  n = min(len(label), room)
  line = line//p_cyan//label(1:n)//p_base
  used = used + n
  room = room - n
  if (room .le. 0) return

  ! one space, then as much of the value as fits
  line = line//' '
  used = used + 1
  room = room - 1
  n = min(len(val), room)
  if (n .gt. 0) line = line//val(1:n)
  used = used + n
  room = room - n

  ! the gap to the next part
  n = min(3, room)
  if (n .gt. 0) line = line//repeat(' ', n)
  used = used + n

end subroutine s_add_part


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_rule(title, width) result(out)

! ==== Description
!! A horizontal rule with a title: "--- title -----...", exactly `width` characters.

! ==== Declarations
  character(len=*), intent(in)  :: title !! title in the rule
  integer         , intent(in)  :: width !! wanted width
  character(len=:), allocatable :: out   !! the rule

! ==== Instructions
  out = f_fit('--- '//title//' '//repeat('-', max(width, 0)), width)

end function f_rule


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_fit(text, width) result(out)

! ==== Description
!! Cuts or pads text to exactly `width` characters (bytes), so that a line always
!! overwrites the old one.

! ==== Declarations
  character(len=*), intent(in)  :: text  !! the text
  integer         , intent(in)  :: width !! wanted width
  character(len=:), allocatable :: out   !! text of that width

! ==== Instructions
  if (len(text) .ge. width) then
    out = text(1:max(width, 0))
  else
    out = text//repeat(' ', width - len(text))
  endif

end function f_fit


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_goto(row, col) result(seq)

! ==== Description
!! Escape sequence that moves the cursor to a screen row and column (1-based).

! ==== Declarations
  integer          , intent(in)  :: row, col !! position
  character(len=:) , allocatable :: seq      !! the sequence
  character(len=32)              :: buf      !! position as text

! ==== Instructions
  write(buf,'(I0,";",I0,"H")') row, col
  seq = c_esc//'['//trim(buf)

end function f_goto


! ==================================================================== !
! -------------------------------------------------------------------- !
function f_int2str(n) result(text)

! ==== Description
!! An integer as text.

! ==== Declarations
  integer(i4)      , intent(in)  :: n    !! the number
  character(len=:) , allocatable :: text !! the text
  character(len=16)              :: buf  !! formatted number

! ==== Instructions
  write(buf,'(I0)') n
  text = trim(buf)

end function f_int2str


! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine emit(text)

! ==== Description
!! Writes text to the terminal without a line break and flushes it.

! ==== Declarations
  character(len=*), intent(in) :: text !! the text

! ==== Instructions
  write(output_unit,'(A)', advance='no') text
  flush(output_unit)

end subroutine emit

end module ftsk_tui
