!************************************************
!* This test program tests the subroutine find_maxmin -- the core
!* center-finding routine of the tracker. Given a field (MSLP, zeta,
!* etc.), a guess position and a search radius, it runs a single-point
!* Barnes analysis over a search grid around the guess, picks the
!* max/min, then repeatedly halves the search spacing (nhalf times) to
!* refine the location.
!*
!* Every case here uses SYNTHETIC analytic fields with a known answer:
!* Gaussian lows/highs centered at a chosen lat/lon that deliberately
!* does NOT sit on a grid point, so the refinement step has to do real
!* work. Because the Barnes analysis smooths the field, the returned
!* value (xval) is not the exact analytic extremum; the tests check it
!* only loosely, and check position against half a grid cell.
!*
!* Cases:
!*   1. MSLP minimum on a 0.25-deg regional grid, guess ~80 km off
!*   2. zeta maximum, same grid and center (maxmin='max' path)
!*   3. two lows: a weak one near the guess and a much deeper one
!*      ~550 km away (outside the search radius) -- must pick the
!*      near one; 3b repeats this with the deeper low inside the
!*      square search box but outside the circular search radius
!*   4. a 1-deg GLOBAL grid with the low just east of the Greenwich
!*      Meridian and the guess just west of it -- the search must wrap
!*      across 0/360 and return a longitude in [0,360)
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program test_subroutine_find_maxmin

  use access_subroutines
  use trig_vals
  use trkrparms
  use verbose_output

  implicit none

  ! ---- regional 0.25-deg grid: 280E-300E, 30N-10N -------------------
  integer, parameter :: ri_imax = 81, ri_jmax = 81
  real, parameter    :: r_dx = 0.25, r_dy = 0.25
  real, parameter    :: r_lonmin = 280.0, r_latmax = 30.0
  real :: r_lon(ri_imax), r_lat(ri_jmax), r_fxy(ri_imax, ri_jmax)
  logical(1) :: r_vp(ri_imax, ri_jmax)

  ! ---- global 1-deg grid: 0E-359E, 60N-60S ---------------------------
  integer, parameter :: g_imax = 360, g_jmax = 121
  real, parameter    :: g_dx = 1.0, g_dy = 1.0
  real :: g_lon(g_imax), g_lat(g_jmax), g_fxy(g_imax, g_jmax)
  logical(1) :: g_vp(g_imax, g_jmax)

  ! True storm center (not on a grid point) and guess position
  real, parameter :: clon = 290.37, clat = 20.13
  real, parameter :: glon = 289.80, glat = 20.60

  type(trackstuff) :: trkrinfo
  logical(1) :: compflag
  real    :: ctlon, ctlat, xval
  integer :: ifmret, i, j

  pi  = 4. * atan(1.)
  dtr = pi / 180.0
  verb = 0

  do i = 1, ri_imax
    r_lon(i) = r_lonmin + (i-1) * r_dx
  enddo
  do j = 1, ri_jmax
    r_lat(j) = r_latmax - (j-1) * r_dy      ! north-to-south
  enddo
  r_vp = .true.

  !----------------------------------------------
  ! test 1: MSLP minimum, regional grid
  !   1010 mb environment, 40 mb deep Gaussian low, e-folding 150 km
  trkrinfo%gridtype = 'regional'
  do j = 1, ri_jmax
    do i = 1, ri_imax
      r_fxy(i,j) = 1010.0 - 40.0 * gauss(r_lon(i), r_lat(j), clon, clat, 150.0)
    enddo
  enddo

  compflag = .true.
  call find_maxmin(ri_imax, ri_jmax, r_dx, r_dy, 'slp', r_fxy, 'min', 1 &
                  ,glon, glat, r_lon, r_lat, r_vp, trkrinfo           &
                  ,compflag, ctlon, ctlat, xval                       &
                  ,r_lat(1), r_lat(ri_jmax), r_lon(ri_imax), r_lon(1) &
                  ,'regional', ifmret)

  call expect_ok(ifmret, compflag, 'MSLP min')
  call expect_near(ctlon, ctlat, clon, clat, 0.5*r_dx, 'MSLP min')
  ! Barnes smoothing raises the minimum, but it must still be well
  ! below the environment and no lower than the true analytic minimum
  if (xval < 970.0 - 0.01 .or. xval > 1000.0) then
    write(*,*) "Error in test find_maxmin (MSLP min value)"
    write(*,*) "Expected 970 <= xval <= 1000 but got ", xval
    error stop
  endif

  !----------------------------------------------
  ! test 2: zeta maximum, same grid and center
  !   peak 3e-4 s-1 (absolute-vorticity-like magnitude), e-folding 100 km
  do j = 1, ri_jmax
    do i = 1, ri_imax
      r_fxy(i,j) = 3.0e-4 * gauss(r_lon(i), r_lat(j), clon, clat, 100.0)
    enddo
  enddo

  compflag = .true.
  call find_maxmin(ri_imax, ri_jmax, r_dx, r_dy, 'zeta', r_fxy, 'max', 1 &
                  ,glon, glat, r_lon, r_lat, r_vp, trkrinfo            &
                  ,compflag, ctlon, ctlat, xval                        &
                  ,r_lat(1), r_lat(ri_jmax), r_lon(ri_imax), r_lon(1)  &
                  ,'regional', ifmret)

  call expect_ok(ifmret, compflag, 'zeta max')
  call expect_near(ctlon, ctlat, clon, clat, 0.5*r_dx, 'zeta max')
  if (xval <= 0.0 .or. xval > 3.0e-4 + 1.0e-9) then
    write(*,*) "Error in test find_maxmin (zeta max value)"
    write(*,*) "Expected 0 < xval <= 3e-4 but got ", xval
    error stop
  endif

  !----------------------------------------------
  ! test 3: two lows -- a 20 mb low at the true center near the guess
  ! and a much deeper 60 mb low ~5 deg (~550 km) to the east, beyond
  ! the 200 km search radius used for a 0.25-deg grid (rads_fine).
  ! find_maxmin must lock onto the near, weaker low.
  do j = 1, ri_jmax
    do i = 1, ri_imax
      r_fxy(i,j) = 1010.0                                           &
                 - 20.0 * gauss(r_lon(i), r_lat(j), clon, clat, 150.0) &
                 - 60.0 * gauss(r_lon(i), r_lat(j), clon+5.0, clat, 150.0)
    enddo
  enddo

  compflag = .true.
  call find_maxmin(ri_imax, ri_jmax, r_dx, r_dy, 'slp', r_fxy, 'min', 1 &
                  ,glon, glat, r_lon, r_lat, r_vp, trkrinfo           &
                  ,compflag, ctlon, ctlat, xval                       &
                  ,r_lat(1), r_lat(ri_jmax), r_lon(ri_imax), r_lon(1) &
                  ,'regional', ifmret)

  call expect_ok(ifmret, compflag, 'two lows')
  call expect_near(ctlon, ctlat, clon, clat, 0.5*r_dx, 'two lows (picked the far, deeper low?)')

  !----------------------------------------------
  ! test 3b: the far low in test 3 is excluded simply because it lies
  ! outside the square search box (+/- npts = 7 grid points, 1.75 deg
  ! here). This case checks the CIRCULAR radius test (dist > rads)
  ! inside that box: a deeper low sits exactly on the box's NE corner
  ! sample point (guess + 1.75 deg, guess + 1.75 deg), ~265 km from
  ! the guess -- inside the square but outside rads_fine = 200 km, and
  ! so are its nearest neighbouring sample points. Both lows are narrow
  ! (50 km e-folding) so they don't bleed into each other.
  !
  ! NOTE on what rads does and doesn't guarantee: rads only limits
  ! which candidate points are evaluated on the first pass. The Barnes
  ! analysis at an admissible point still "sees" data out to ri
  ! (150 km), and the nhalf refinement passes are not bounded by rads
  ! at all. So a deep low centered only slightly beyond rads -- e.g.
  ! at guess + (1.5, 1.5) deg, ~228 km out -- CAN still capture the
  ! fix via the admissible point at guess + (1.25, 1.25) deg (~190 km).
  ! That is existing behavior, not something this test asserts.
  do j = 1, ri_jmax
    do i = 1, ri_imax
      r_fxy(i,j) = 1010.0                                                   &
                 - 40.0 * gauss(r_lon(i), r_lat(j), clon, clat, 50.0)           &
                 - 60.0 * gauss(r_lon(i), r_lat(j), glon+1.75, glat+1.75, 50.0)
    enddo
  enddo

  compflag = .true.
  call find_maxmin(ri_imax, ri_jmax, r_dx, r_dy, 'slp', r_fxy, 'min', 1 &
                  ,glon, glat, r_lon, r_lat, r_vp, trkrinfo           &
                  ,compflag, ctlon, ctlat, xval                       &
                  ,r_lat(1), r_lat(ri_jmax), r_lon(ri_imax), r_lon(1) &
                  ,'regional', ifmret)

  call expect_ok(ifmret, compflag, 'corner low outside rads')
  call expect_near(ctlon, ctlat, clon, clat, 0.5*r_dx, 'corner low outside rads (search radius ignored?)')

  !----------------------------------------------
  ! test 4: global grid, low just EAST of the Greenwich Meridian
  ! (0.4E, 15.3N) with the guess just WEST of it (359.6E, 15.0N).
  ! The search grid straddles 0/360 and must wrap.
  do i = 1, g_imax
    g_lon(i) = (i-1) * g_dx
  enddo
  do j = 1, g_jmax
    g_lat(j) = 60.0 - (j-1) * g_dy
  enddo
  g_vp = .true.
  trkrinfo%gridtype = 'global'

  do j = 1, g_jmax
    do i = 1, g_imax
      g_fxy(i,j) = 1010.0 - 40.0 * gauss(g_lon(i), g_lat(j), 0.4, 15.3, 250.0)
    enddo
  enddo

  compflag = .true.
  call find_maxmin(g_imax, g_jmax, g_dx, g_dy, 'slp', g_fxy, 'min', 1 &
                  ,359.6, 15.0, g_lon, g_lat, g_vp, trkrinfo        &
                  ,compflag, ctlon, ctlat, xval                     &
                  ,g_lat(1), g_lat(g_jmax), g_lon(g_imax), g_lon(1) &
                  ,'global', ifmret)

  call expect_ok(ifmret, compflag, 'global GM wrap')
  if (ctlon < 0.0 .or. ctlon >= 360.0) then
    write(*,*) "Error in test find_maxmin (global GM wrap)"
    write(*,*) "ctlon should be in [0,360) but got ", ctlon
    error stop
  endif
  call expect_near(ctlon, ctlat, 0.4, 15.3, 0.5*g_dx, 'global GM wrap')

contains

  ! Gaussian bump of unit height centered at (lon0,lat0) with
  ! e-folding radius efold_km, using a local flat-earth distance that
  ! handles longitude differences across the 0/360 seam.
  real function gauss(lon, lat, lon0, lat0, efold_km)
    real, intent(in) :: lon, lat, lon0, lat0, efold_km
    real :: dlon, xkm, ykm
    dlon = lon - lon0
    if (dlon >  180.0) dlon = dlon - 360.0
    if (dlon < -180.0) dlon = dlon + 360.0
    xkm = dlon * dtk * cos(lat0 * dtr)
    ykm = (lat - lat0) * dtk
    gauss = exp(-(xkm*xkm + ykm*ykm) / (efold_km*efold_km))
  end function gauss

  subroutine expect_ok(ifmret, compflag, label)
    integer, intent(in) :: ifmret
    logical(1), intent(in) :: compflag
    character(*), intent(in) :: label
    if (ifmret /= 0 .or. .not. compflag) then
      write(*,*) "Error in test find_maxmin (", label, ")"
      write(*,*) "Expected ifmret=0, compflag=T but got ", ifmret, compflag
      error stop
    endif
  end subroutine expect_ok

  subroutine expect_near(lon, lat, lon0, lat0, tol_deg, label)
    real, intent(in) :: lon, lat, lon0, lat0, tol_deg
    character(*), intent(in) :: label
    real :: dlon
    dlon = lon - lon0
    if (dlon >  180.0) dlon = dlon - 360.0
    if (dlon < -180.0) dlon = dlon + 360.0
    if (abs(dlon) > tol_deg .or. abs(lat - lat0) > tol_deg) then
      write(*,*) "Error in test find_maxmin (", label, ")"
      write(*,*) "Expected center near (", lon0, ",", lat0, ") within " &
                 ,tol_deg, " deg"
      write(*,*) "but got (", lon, ",", lat, ")"
      error stop
    endif
  end subroutine expect_near

end program test_subroutine_find_maxmin
