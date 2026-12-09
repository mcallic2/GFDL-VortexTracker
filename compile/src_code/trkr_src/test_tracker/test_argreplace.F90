!************************************************
!* This test program tests the subroutine argreplace, which builds the
!* per-forecast command by replacing a placeholder token (e.g. %[FHOUR]
!* or %[FMIN]) in a fixed-length command string with an integer value.
!* argreplace handles four placement cases separately -- token in the
!* middle, at the start, at the end, and as the entire string -- so
!* each gets its own check, along with "token not present" and
!* "token present twice".
!*
!* KNOWN EDGE CASE (not asserted here, flagged for review):
!* the middle/start branches test i2 < n, where i2 is the first index
!* AFTER the token. When exactly one non-blank character follows the
!* token and fills the buffer (i2 == n), that character is dropped
!* (e.g. n=10, "run %[FH]x" -> "run 6", not "run 6x"). In production
!* the command buffer is long and blank-padded, so the dropped char is
!* a trailing blank and this never matters in practice.
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program test_subroutine_argreplace

  use access_subroutines

  implicit none

  integer, parameter :: n = 40
  character(n) :: arg

  !----------------------------------------------
  ! test 1: token in the middle of the string
  arg = 'script.sh %[FHOUR] done'
  call argreplace(arg, n, '%[FHOUR]', 126)
  call check(arg, 'script.sh 126 done', 'token in middle')

  !----------------------------------------------
  ! test 2: token at the start of the string
  arg = '%[FMIN] minutes'
  call argreplace(arg, n, '%[FMIN]', 7560)
  call check(arg, '7560 minutes', 'token at start')

  !----------------------------------------------
  ! test 3: token at the very end of a full buffer (no trailing room)
  arg = repeat('x', n - 8) // '%[FHOUR]'
  call argreplace(arg, n, '%[FHOUR]', 6)
  call check(arg, repeat('x', n - 8) // '6', 'token at end')

  !----------------------------------------------
  ! test 4: token is the entire string
  call whole_string_case()

  !----------------------------------------------
  ! test 5: token not present -> string unchanged
  arg = 'nothing to replace here'
  call argreplace(arg, n, '%[FHOUR]', 42)
  call check(arg, 'nothing to replace here', 'token absent')

  !----------------------------------------------
  ! test 6: token present twice -> only the FIRST occurrence replaced
  ! (the caller is expected to loop if it wants every occurrence)
  arg = 'a %[FHOUR] b %[FHOUR]'
  call argreplace(arg, n, '%[FHOUR]', 12)
  call check(arg, 'a 12 b %[FHOUR]', 'first occurrence only')

  !----------------------------------------------
  ! test 7: zero and negative values are written with I0 formatting
  arg = 'f=%[FHOUR];'
  call argreplace(arg, n, '%[FHOUR]', 0)
  call check(arg, 'f=0;', 'zero value')

  arg = 'f=%[FHOUR];'
  call argreplace(arg, n, '%[FHOUR]', -6)
  call check(arg, 'f=-6;', 'negative value')

contains

  subroutine whole_string_case()
    integer, parameter :: m = 8
    character(m) :: short_arg
    short_arg = '%[FHOUR]'
    call argreplace(short_arg, m, '%[FHOUR]', 120)
    if (trim(short_arg) /= '120') then
      write(*,*) "Error in test argreplace (token is entire string)"
      write(*,*) "Expected '120' but got '", trim(short_arg), "'"
      error stop
    endif
  end subroutine whole_string_case

  subroutine check(got, expected, label)
    character(*), intent(in) :: got, expected, label
    if (trim(got) /= trim(expected)) then
      write(*,*) "Error in test argreplace (", label, ")"
      write(*,*) "Expected '", trim(expected), "'"
      write(*,*) "     got '", trim(got), "'"
      error stop
    endif
  end subroutine check

end program test_subroutine_argreplace
