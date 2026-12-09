!************************************************
!* This test program tests the subroutine thickness_calc, which fills
!* the module-level thick array with three layer thicknesses computed
!* from the module-level hgt array:
!*   thick(:,:,1) = 500-850 mb  (hgt level 3 - hgt level 1)
!*   thick(:,:,2) = 200-500 mb  (hgt level 4 - hgt level 3)
!*   thick(:,:,3) = 200-850 mb  (hgt level 4 - hgt level 1)
!* where hgt levels 1-4 are 850, 700, 500 and 200 mb. Invalid points
!* (vp = .false.) must be set to -999 in all three layers.
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program test_subroutine_thickness_calc

  use access_subroutines
  use tracked_parms
  use verbose_output

  implicit none

  integer, parameter :: test_imax = 4, test_jmax = 3
  real, parameter    :: tol = 1.0e-3
  logical(1) :: test_vp(test_imax,test_jmax)
  real    :: z850, z700, z500, z200
  integer :: i, j

  verb = 0

  allocate(hgt(test_imax, test_jmax, 4))
  allocate(thick(test_imax, test_jmax, 3))
  thick = 0.0

  ! Realistic tropical geopotential heights (m) that vary across the
  ! grid, so a wrong level index can't accidentally give the right
  ! answer. The 700 mb level is deliberately set to an outlier value:
  ! it is not used by any layer, so it must never show up in thick.
  do j = 1, test_jmax
    do i = 1, test_imax
      hgt(i,j,1) = 1500.0  + 10.0*i + 1.0*j   ! 850 mb
      hgt(i,j,2) = 99999.0                     ! 700 mb (unused)
      hgt(i,j,3) = 5850.0  + 20.0*i + 2.0*j   ! 500 mb
      hgt(i,j,4) = 12400.0 + 40.0*i + 4.0*j   ! 200 mb
    enddo
  enddo

  test_vp = .true.
  test_vp(2,2) = .false.
  test_vp(4,1) = .false.

  call thickness_calc(test_imax, test_jmax, test_vp)

  do j = 1, test_jmax
    do i = 1, test_imax

      if (.not. test_vp(i,j)) then
        !----------------------------------------------
        ! test 1: invalid points are -999 in every layer
        if (any(thick(i,j,:) /= -999.0)) then
          write(*,*) "Error in test thickness_calc (invalid point not -999)"
          write(*,*) "At i=", i, " j=", j, " got ", thick(i,j,:)
          error stop
        endif
        cycle
      endif

      z850 = hgt(i,j,1); z700 = hgt(i,j,2)
      z500 = hgt(i,j,3); z200 = hgt(i,j,4)

      !----------------------------------------------
      ! test 2: each layer uses the right pair of levels
      if (abs(thick(i,j,1) - (z500 - z850)) > tol) then
        write(*,*) "Error in test thickness_calc (500-850 layer)"
        write(*,*) "At i=", i, " j=", j, " expected ", z500 - z850, &
                   " but got ", thick(i,j,1)
        error stop
      endif
      if (abs(thick(i,j,2) - (z200 - z500)) > tol) then
        write(*,*) "Error in test thickness_calc (200-500 layer)"
        write(*,*) "At i=", i, " j=", j, " expected ", z200 - z500, &
                   " but got ", thick(i,j,2)
        error stop
      endif
      if (abs(thick(i,j,3) - (z200 - z850)) > tol) then
        write(*,*) "Error in test thickness_calc (200-850 layer)"
        write(*,*) "At i=", i, " j=", j, " expected ", z200 - z850, &
                   " but got ", thick(i,j,3)
        error stop
      endif

      !----------------------------------------------
      ! test 3: layers are additive -- (500-850) + (200-500) = (200-850)
      if (abs(thick(i,j,1) + thick(i,j,2) - thick(i,j,3)) > tol) then
        write(*,*) "Error in test thickness_calc (layers not additive)"
        write(*,*) "At i=", i, " j=", j
        error stop
      endif

    enddo
  enddo

  deallocate(hgt, thick)

end program test_subroutine_thickness_calc
