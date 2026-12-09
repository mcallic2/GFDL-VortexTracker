!************************************************
!* This test program tests the subroutine subtract_cor, which converts
!* the module-level zeta array from absolute to relative vorticity by
!* subtracting the Coriolis parameter f = 2*omega*sin(lat) at each
!* grid row. Points flagged invalid (valid_pt = .false.) and points
!* holding the -999 / -9999 missing-value sentinels must be left alone.
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program test_subroutine_subtract_cor

  use access_subroutines
  use trig_vals
  use grid_bounds
  use tracked_parms

  implicit none

  integer, parameter :: test_imax = 3, test_jmax = 5, nlev = 2
  real, parameter    :: zval = 5.0e-5     ! starting absolute vorticity
  real, parameter    :: tol  = 1.0e-9
  real    :: test_dy, f_expected, rlat
  logical(1) :: test_vp(test_imax,test_jmax)
  integer :: i, j

  ! trig_vals declares pi and dtr but does not initialize them (they
  ! are set at runtime in gettrk_main.f); subtract_cor needs dtr.
  pi  = 4. * atan(1.)
  dtr = pi / 180.0

  ! Grid rows sit at 30N, 15N, 0 (equator), 15S, 30S
  test_dy = 15.0
  glatmax = 30.0

  allocate(zeta(test_imax, test_jmax, nlev))
  zeta = zval
  test_vp = .true.

  ! Special points:
  !   (1,1) invalid point             -> must be untouched
  !   (2,1) -999 missing sentinel     -> must stay -999
  !   (3,1) -9999 missing sentinel    -> must stay -9999
  test_vp(1,1) = .false.
  zeta(2,1,1)  = -999.0
  zeta(3,1,1)  = -9999.0

  call subtract_cor(test_imax, test_jmax, test_dy, 1, test_vp)

  !----------------------------------------------
  ! test 1: invalid point and missing sentinels are left unchanged
  if (abs(zeta(1,1,1) - zval) > tol) then
    write(*,*) "Error in test subtract_cor (invalid point was modified)"
    write(*,*) "Expected ", zval, " but got ", zeta(1,1,1)
    error stop
  endif
  if (zeta(2,1,1) /= -999.0) then
    write(*,*) "Error in test subtract_cor (-999 sentinel was modified)"
    write(*,*) "Got ", zeta(2,1,1)
    error stop
  endif
  if (zeta(3,1,1) /= -9999.0) then
    write(*,*) "Error in test subtract_cor (-9999 sentinel was modified)"
    write(*,*) "Got ", zeta(3,1,1)
    error stop
  endif

  !----------------------------------------------
  ! test 2: every other valid point has f(lat) subtracted, with
  ! f = 2*omega*sin(lat). Rows 2-5 cover both hemispheres and the
  ! equator (every column of row 1 is a special point, checked above).
  do j = 2, test_jmax
    rlat = glatmax - (j-1) * test_dy
    f_expected = 2.0 * omega * sin(rlat * dtr)
    do i = 1, test_imax
      if (abs(zeta(i,j,1) - (zval - f_expected)) > tol) then
        write(*,*) "Error in test subtract_cor (wrong relative vorticity)"
        write(*,*) "At i=", i, " j=", j, " lat=", rlat
        write(*,*) "Expected ", zval - f_expected, " but got ", zeta(i,j,1)
        error stop
      endif
    enddo
  enddo

  !----------------------------------------------
  ! test 3: at the equator f = 0, so zeta is unchanged (row 3)
  do i = 1, test_imax
    if (abs(zeta(i,3,1) - zval) > tol) then
      write(*,*) "Error in test subtract_cor (equator should be unchanged)"
      write(*,*) "Expected ", zval, " but got ", zeta(i,3,1)
      error stop
    endif
  enddo

  !----------------------------------------------
  ! test 4: Coriolis is antisymmetric about the equator -- the change
  ! at 15N (row 2) and 15S (row 4) must be equal and opposite
  if (abs((zeta(1,2,1) - zval) + (zeta(1,4,1) - zval)) > tol) then
    write(*,*) "Error in test subtract_cor (not antisymmetric about equator)"
    write(*,*) "15N change: ", zeta(1,2,1) - zval, &
               " 15S change: ", zeta(1,4,1) - zval
    error stop
  endif

  !----------------------------------------------
  ! test 5: only the requested level is touched -- level 2 must still
  ! hold the original value everywhere
  if (any(abs(zeta(:,:,2) - zval) > tol)) then
    write(*,*) "Error in test subtract_cor (wrong level was modified)"
    error stop
  endif

  deallocate(zeta)

end program test_subroutine_subtract_cor
