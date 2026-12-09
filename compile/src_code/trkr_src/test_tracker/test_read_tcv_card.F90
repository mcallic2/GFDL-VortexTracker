!************************************************
!* This is a REGRESSION test, not a pure unit test (see the header
!* comment in test_getdata_grib.F90 for what that distinction means).
!* It runs read_tcv_card against the real tcvitals files already used
!* by the GRIB2 and NetCDF regression tests:
!*   test_data/vitals.2023092912  (4 storms; Philippe/Rina case)
!*   test_data/vitals.2023082900  (6 storms; Idalia case, with the
!*                                 longer 2020s-era record layout)
!* and checks the decoded storm records, the conversion of vitals
!* positions into the 0-360E first-guess arrays (slonfg/slatfg), and
!* the storm-count bookkeeping for "tracker" vs. "tcgen" run types.
!*
!* IMPORTANT: read_tcv_card does not take a filename argument -- it
!* opens the hardcoded name "tcvit_rsmc_storms.txt" in the current
!* working directory. In a real run, run/subscripts/IOfiles.sh copies
!* vitals.${ymdh} to that name before gettrk.x starts, so the
!* "tcv_card format" is simply the standard tcvitals format. This
!* test does the same copy at runtime (same workaround as
!* test_read_nlists.F90 / test_read_fhours.F90), and will leave a
!* tcvit_rsmc_storms.txt behind in whatever directory it's run from.
!*
!* read_tcv_card also never CLOSEs its unit and allocates the
!* def_vitals module arrays without checking whether they are already
!* allocated, so between calls this test closes the unit and
!* deallocates those arrays itself (see reset_vitals below).
!*
!* Test 5 uses a small SYNTHETIC southern-hemisphere record (no real
!* SH storm appears in either fixture), written at runtime.
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program test_read_tcv_card

  use access_subroutines
  use def_vitals
  use set_max_parms
  use trkrparms
  use verbose_output

  implicit none

#ifndef VITALS_GRIB_FILE
#define VITALS_GRIB_FILE "test_data/vitals.2023092912"
#endif
#ifndef VITALS_NCDF_FILE
#define VITALS_NCDF_FILE "test_data/vitals.2023082900"
#endif

  integer, parameter :: lucard = 12
  real, parameter    :: tol = 1.0e-3
  type (trackstuff)  :: trkrinfo
  integer :: maxstorm, numtcv, iret

  verb = 0

  !----------------------------------------------
  ! test 1: Philippe/Rina vitals, tracker run
  call execute_command_line('cp ' // VITALS_GRIB_FILE // ' ./tcvit_rsmc_storms.txt')
  trkrinfo%type = 'tracker'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)

  call expect_int(iret, 0, 'grib vitals: iret')
  call expect_int(numtcv, 4, 'grib vitals: numtcv')
  call expect_int(maxstorm, 4, 'grib vitals: maxstorm = numtcv for tracker')
  if (any(stormswitch /= 1)) call fail('grib vitals: all stormswitch should be 1')

  ! Every field of one full record (NHC 17L PHILIPPE)
  ! NHC  17L PHILIPPE  20230929 1200 184N 0553W 245 010 1003 1008 0334 21 148 0222 0222 -999 -999 M
  call expect_str(storm(3)%tcv_center,     'NHC ', 'philippe: center')
  call expect_str(storm(3)%tcv_storm_id,   '17L ', 'philippe: storm id')
  call expect_str(storm(3)%tcv_storm_name, 'PHILIPPE ', 'philippe: name')
  call expect_int(storm(3)%tcv_ymd,  20230929, 'philippe: ymd')
  call expect_int(storm(3)%tcv_hhmm, 1200,     'philippe: hhmm')
  call expect_int(storm(3)%tcv_lat,  184,      'philippe: lat*10')
  call expect_str(storm(3)%tcv_latns, 'N',     'philippe: N/S')
  call expect_int(storm(3)%tcv_lon,  553,      'philippe: lon*10')
  call expect_str(storm(3)%tcv_lonew, 'W',     'philippe: E/W')
  call expect_int(storm(3)%tcv_stdir,   245,   'philippe: storm dir')
  call expect_int(storm(3)%tcv_stspd,   10,    'philippe: storm speed')
  call expect_int(storm(3)%tcv_pcen,    1003,  'philippe: pcen')
  call expect_int(storm(3)%tcv_penv,    1008,  'philippe: penv')
  call expect_int(storm(3)%tcv_penvrad, 334,   'philippe: penv radius')
  call expect_int(storm(3)%tcv_vmax,    21,    'philippe: vmax')
  call expect_int(storm(3)%tcv_vmaxrad, 148,   'philippe: rmw')
  call expect_int(storm(3)%tcv_r15ne,   222,   'philippe: r15 NE')
  call expect_int(storm(3)%tcv_r15se,   222,   'philippe: r15 SE')
  call expect_int(storm(3)%tcv_r15sw,   -999,  'philippe: r15 SW (missing)')
  call expect_int(storm(3)%tcv_r15nw,   -999,  'philippe: r15 NW (missing)')
  call expect_str(storm(3)%tcv_depth,   'M',   'philippe: depth')

  ! First-guess positions, converted to 0-360E:
  !   14W  15.5N 134.2E -> (134.2, 15.5)   east lon kept as-is
  !   17L  18.4N  55.3W -> (304.7, 18.4)   west lon -> 360 - lon
  !   18L  19.1N  46.7W -> (313.3, 19.1)
  call expect_real(slonfg(1,1), 134.2, 'JTWC 14W first-guess lon (E)')
  call expect_real(slatfg(1,1),  15.5, 'JTWC 14W first-guess lat')
  call expect_real(slonfg(3,1), 304.7, 'PHILIPPE first-guess lon (W->E)')
  call expect_real(slatfg(3,1),  18.4, 'PHILIPPE first-guess lat')
  call expect_real(slonfg(4,1), 313.3, 'RINA first-guess lon (W->E)')
  call expect_real(slatfg(4,1),  19.1, 'RINA first-guess lat')
  ! Only forecast time 1 is filled in; later times start at zero
  if (any(slonfg(:,2:) /= 0.0) .or. any(slatfg(:,2:) /= 0.0)) &
    call fail('grib vitals: slonfg/slatfg beyond time 1 should be 0')

  call reset_vitals()

  !----------------------------------------------
  ! test 2: Idalia vitals (6 storms, longer record layout with extra
  ! trailing columns that the tcvcard format must simply ignore)
  call execute_command_line('cp ' // VITALS_NCDF_FILE // ' ./tcvit_rsmc_storms.txt')
  trkrinfo%type = 'tracker'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)

  call expect_int(iret, 0, 'ncdf vitals: iret')
  call expect_int(numtcv, 6, 'ncdf vitals: numtcv')
  call expect_int(maxstorm, 6, 'ncdf vitals: maxstorm')
  call expect_str(storm(4)%tcv_storm_id,   '10L ', 'idalia: storm id')
  call expect_str(storm(4)%tcv_storm_name, 'IDALIA   ', 'idalia: name')
  call expect_int(storm(4)%tcv_pcen, 983, 'idalia: pcen')
  call expect_str(storm(4)%tcv_depth, 'D', 'idalia: depth (last field before extra columns)')
  ! NHC 10L IDALIA 218N 0851W -> (274.9, 21.8)
  call expect_real(slonfg(4,1), 274.9, 'IDALIA first-guess lon')
  call expect_real(slatfg(4,1),  21.8, 'IDALIA first-guess lat')
  ! NHC 90C INVEST 081N 1505W -> (209.5, 8.1): a W lon > 100 degrees
  call expect_real(slonfg(5,1), 209.5, '90C first-guess lon')

  call reset_vitals()

  !----------------------------------------------
  ! test 3: tcgen run with the same file -- maxstorm comes from
  ! set_max_parms (maxstorm_mg), the 6 vitals storms are flagged as
  ! known ('TCV', stormswitch=1), and every remaining slot is left
  ! open for storms found on the fly ('FOF', stormswitch=3)
  trkrinfo%type = 'tcgen'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)

  call expect_int(iret, 0, 'tcgen: iret')
  call expect_int(numtcv, 6, 'tcgen: numtcv')
  call expect_int(maxstorm, maxstorm_mg, 'tcgen: maxstorm = maxstorm_mg')
  if (any(stormswitch(1:6) /= 1)) call fail('tcgen: vitals storms should have stormswitch=1')
  if (any(stormswitch(7:) /= 3))  call fail('tcgen: open slots should have stormswitch=3')
  if (any(stcvtype(1:6) /= 'TCV')) call fail('tcgen: vitals storms should be TCV')
  if (any(stcvtype(7:) /= 'FOF'))  call fail('tcgen: open slots should be FOF')
  call expect_real(slonfg(4,1), 274.9, 'tcgen: IDALIA first-guess lon')

  call reset_vitals()

  !----------------------------------------------
  ! test 4: missing vitals file -- fatal (iret=99) for a tracker run
  call execute_command_line('rm -f ./tcvit_rsmc_storms.txt')
  trkrinfo%type = 'tracker'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)
  call expect_int(iret, 99, 'missing file, tracker run: iret')

  ! ...but allowed for a tcgen run (0 vitals storms, all slots FOF)
  trkrinfo%type = 'tcgen'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)
  call expect_int(iret, 0, 'missing file, tcgen run: iret')
  call expect_int(numtcv, 0, 'missing file, tcgen run: numtcv')
  if (any(stormswitch /= 3)) call fail('missing file, tcgen: all slots should be 3')

  call reset_vitals()

  !----------------------------------------------
  ! test 5: SYNTHETIC southern-hemisphere record -- lat must become
  ! negative; an E longitude is kept as-is
  open (unit=31, file='tcvit_rsmc_storms.txt', status='replace')
  write (31,'(a)') 'JTWC 05S TESTSH    20230115 0600 152S 0457E 200 030 0990 1006 0300 25 040 0150 0150 0150 0150 M'
  close (31)
  trkrinfo%type = 'tracker'
  call read_tcv_card(lucard, maxstorm, trkrinfo, numtcv, iret)
  call expect_int(iret, 0, 'SH vitals: iret')
  call expect_int(numtcv, 1, 'SH vitals: numtcv')
  call expect_real(slatfg(1,1), -15.2, 'SH vitals: lat should be negative')
  call expect_real(slonfg(1,1),  45.7, 'SH vitals: E lon kept as-is')

  call reset_vitals()

contains

  subroutine reset_vitals()
    logical :: is_open
    inquire (unit=lucard, opened=is_open)
    if (is_open) close (lucard)
    if (allocated(stormswitch)) deallocate (stormswitch)
    if (allocated(storm))       deallocate (storm)
    if (allocated(slonfg))      deallocate (slonfg)
    if (allocated(slatfg))      deallocate (slatfg)
    if (allocated(stcvtype))    deallocate (stcvtype)
  end subroutine reset_vitals

  subroutine fail(label)
    character(*), intent(in) :: label
    write(*,*) "Error in test read_tcv_card (", label, ")"
    error stop
  end subroutine fail

  subroutine expect_int(got, expected, label)
    integer, intent(in) :: got, expected
    character(*), intent(in) :: label
    if (got /= expected) then
      write(*,*) "Error in test read_tcv_card (", label, ")"
      write(*,*) "Expected ", expected, " but got ", got
      error stop
    endif
  end subroutine expect_int

  subroutine expect_real(got, expected, label)
    real, intent(in) :: got, expected
    character(*), intent(in) :: label
    if (abs(got - expected) > tol) then
      write(*,*) "Error in test read_tcv_card (", label, ")"
      write(*,*) "Expected ", expected, " but got ", got
      error stop
    endif
  end subroutine expect_real

  subroutine expect_str(got, expected, label)
    character(*), intent(in) :: got, expected
    character(*), intent(in) :: label
    if (got /= expected) then
      write(*,*) "Error in test read_tcv_card (", label, ")"
      write(*,*) "Expected '", expected, "' but got '", got, "'"
      error stop
    endif
  end subroutine expect_str

end program test_read_tcv_card
