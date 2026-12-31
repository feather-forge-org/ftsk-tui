module ftsk_pal

! |--------------------------------------------------------------------|
! | ftsk-tui - tui for fast task (a fortran task manager)              |
! |                                                                    |
! | about                                                              |
! | -----                                                              |
! | Colours that only the tui needs: backgrounds and a few text        |
! | colours, 24-bit. They come from the current theme (a file in the   |
! | palettes.json, see ftsk_thm; ftsk-pastels is the default).         |
! | Every element sets its own text and background colour, so the look |
! | does not depend on the terminal theme. The colours shared with the |
! | command line (p_dim, p_red, p_yellow, p_cyan) are in ftsk_con.     |
! |                                                                    |
! | license : MIT                                                      |
! | author  : Sebastian G. Mutz (sebastian@mutz.science)               |
! |--------------------------------------------------------------------|

!! Palette of the tui.

  ! load modules
  use :: ftsk_api, only: ftsk_theme_code

  ! basic options
  implicit none
  private

  ! declare public entities
  public :: s_pal_init
  public :: p_base, p_bg_banner, p_bg_title, p_bg_head, p_bg_sel, p_fg, p_rule, p_orange

  ! ESC[38;2;R;G;Bm sets the text colour, ESC[48;2;R;G;Bm the background (set by s_pal_init)
  character(len=19) :: p_bg        = '' !! screen background
  character(len=19) :: p_bg_banner = '' !! heading banner
  character(len=19) :: p_bg_title  = '' !! title bar
  character(len=19) :: p_bg_head   = '' !! column headings
  character(len=19) :: p_bg_sel    = '' !! selected row (fainter than the title bar)
  character(len=19) :: p_fg        = '' !! normal text
  character(len=19) :: p_rule      = '' !! rules between the blocks
  character(len=19) :: p_orange    = '' !! keys in the help
  character(len=38) :: p_base      = '' !! text and background of the screen

contains

! ==================================================================== !
! -------------------------------------------------------------------- !
subroutine s_pal_init()

! ==== Description
!! Takes the colours from the current theme (the values here are used for a colour that the
!! theme does not have: the default theme, ftsk-pastels). Call it after the theme was loaded or
!! changed.

! ==== Instructions
  ! one colour per role, with a fallback for themes that lack it
  p_bg        = ftsk_theme_code('bg', '383838')
  p_bg_banner = ftsk_theme_code('bg_banner', '5c7a7a')
  p_bg_title  = ftsk_theme_code('bg_title', '48525e')
  p_bg_head   = ftsk_theme_code('bg_head', '444444')
  p_bg_sel    = ftsk_theme_code('bg_sel', '40454c')
  p_fg        = ftsk_theme_code('fg', 'dcdccc')
  p_rule      = ftsk_theme_code('rule', '6e6e6e')
  p_orange    = ftsk_theme_code('orange', 'dfaf8f')
  ! default text and background together
  p_base      = p_bg//p_fg

end subroutine s_pal_init

end module ftsk_pal
