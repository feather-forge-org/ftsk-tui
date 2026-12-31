program main

! |--------------------------------------------------------------------|
! | ftsk-tui - tui for fast task (a fortran task manager)              |
! |                                                                    |
! | about                                                              |
! | -----                                                              |
! | Programme entry point.                                             |
! |                                                                    |
! | license : MIT                                                      |
! | author  : Sebastian G. Mutz (sebastian@mutz.science)               |
! |--------------------------------------------------------------------|

  ! load modules
  use :: ftsk_tui, only: s_run_tui

  ! basic options
  implicit none

! ==== Instructions
  call s_run_tui()

end program main
