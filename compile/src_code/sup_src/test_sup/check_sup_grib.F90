!************************************************
!* Independent checker for the GRIB2 output of tave.x and vint.x.
!*
!* It shares no code with tave/vint: it reads the INPUT fixture and the
!* program's OUTPUT file directly with NCEPLIBS-g2 (no index files),
!* computes what the output should be, and compares.
!*
!* Usage:
!*   check_sup_grib.x tave <input.grib2> <output.grib2>
!*     Expected: ONE temperature record (cat 0, parm 0) on isobaric
!*     level 401 mb (tave's marker for the 300-500 mb layer mean)
!*     whose value at every point is the plain arithmetic mean of the
!*     input temperature at 300, 350, 400, 450 and 500 mb.
!*
!*   check_sup_grib.x vint <input.grib2> <output.grib2> <levels file> <iparm>
!*     iparm = 7 (height, outputs 300..900 mb) or 11 (temperature,
!*     outputs 300..500 mb), every 50 mb. For each output level:
!*       - if it is one of the input levels listed in <levels file>,
!*         the output must equal the input at that level;
!*       - otherwise it must equal linear interpolation in ln(p)
!*         between the nearest listed input levels above and below.
!*     As a physical sanity check, interpolated levels are also
!*     compared with the fixture's REAL data at that level (which
!*     vint was not given). Linear-in-ln(p) interpolation is only exact
!*     for an isothermal layer; its real error grows with the layer's
!*     temperature change and the gap size, roughly
!*     (R/g) * dT * dln(p) / 8 for height -- ~40 m across this
!*     fixture's 250-400 mb gap, as observed. So the check is relative:
!*     the domain-mean |interp - real| must be < 15% of the domain-mean
!*     change across the bracketing gap |X(lower) - X(upper)|. On this
!*     fixture that ratio is ~2% for height and temperature, while
!*     reading the wrong 50-mb level would give ~30% or more.
!*
!* Tolerances for the exact comparisons come from GRIB2 packing: both
!* tools re-pack output with the input field's binary/decimal scale
!* factors, so values are quantized to 2**E * 10**(-D) (0.01 K for the
!* fixture's temperature, 0.02 m for its heights). We allow 0.01 K and
!* 0.05 m.
!*
!* Exit status 0 = pass, 1 = fail (with a message).
!*
!* Created by: Caitlyn McAllister
!* Email: caitlyn.mcallister@noaa.gov
!************************************************
program check_sup_grib

  use grib_mod

  implicit none

  integer, parameter :: luin = 11, luout = 12
  character(len=512) :: mode, fin, fout, flevs, cparm
  integer :: iret, iparm, cat, num, nout, k, n, npts
  integer :: inlevs(100), ninlevs, ix, lev
  real(8), allocatable :: tsum(:), expected(:), truth(:), lower(:), upper(:)
  real(8) :: tol_exact, pout, pu, pl, maxerr, ratio, maxratio
  real(8), parameter :: max_ratio = 0.15d0
  type(gribfield) :: gfld
  logical :: is_input_level

  call get_command_argument(1, mode)
  call get_command_argument(2, fin)
  call get_command_argument(3, fout)

  call baopenr(luin, trim(fin), iret)
  if (iret /= 0) call fail('cannot open input ' // trim(fin))
  call baopenr(luout, trim(fout), iret)
  if (iret /= 0) call fail('cannot open output ' // trim(fout))

  select case (trim(mode))

  !==================================================================
  case ('tave')

    tol_exact = 0.01d0

    do k = 1, 5
      lev = 300 + (k-1)*50
      call read_rec(luin, 0, 0, lev*100, gfld, iret)
      if (iret /= 0) call fail('fixture lacks input temperature level')
      if (k == 1) then
        npts = gfld%ngrdpts
        allocate(tsum(npts)); tsum = 0.d0
      endif
      tsum = tsum + gfld%fld(1:npts)
      call gf_free(gfld)
    enddo
    allocate(expected(npts)); expected = tsum / 5.d0

    ! exactly one record in the output, on level 401 mb
    if (count_records(luout) /= 1) call fail('tave output should hold exactly 1 record')
    call read_rec(luout, 0, 0, 40100, gfld, iret)
    if (iret /= 0) call fail('tave output has no TMP record at level 401 mb (40100 Pa)')
    if (gfld%ngrdpts /= npts) call fail('tave output grid size differs from input')

    maxerr = maxval(abs(gfld%fld(1:npts) - expected))
    write(*,'(a,f10.5,a,f8.3,a)') ' tave: max |output - mean(300..500)| = ', maxerr, &
         ' K  (mean field range ', maxval(expected)-minval(expected), ' K)'
    if (maxerr > tol_exact) call fail('tave output is not the 300-500 mb mean')
    write(*,*) 'PASS: tave'

  !==================================================================
  case ('vint')

    call get_command_argument(4, flevs)
    call get_command_argument(5, cparm)
    read (cparm, *) iparm
    if (iparm == 7) then
      cat = 3; num = 5; nout = 13; tol_exact = 0.05d0
    else if (iparm == 11) then
      cat = 0; num = 0; nout = 5;  tol_exact = 0.01d0
    else
      call fail('iparm must be 7 or 11')
    endif

    ! read the input levels vint was told to use (format i4,1x,i4)
    ninlevs = 0
    open (20, file=trim(flevs), status='old')
    do
      read (20, '(i4,1x,i4)', end=10) ix, lev
      ninlevs = ninlevs + 1
      inlevs(ninlevs) = lev
    enddo
 10 close (20)

    if (count_records(luout) /= nout) call fail('vint output has the wrong number of records')

    maxerr = 0.d0; maxratio = 0.d0
    do k = 1, nout
      lev = 300 + (k-1)*50
      pout = dble(lev)

      is_input_level = any(inlevs(1:ninlevs) == lev)
      if (is_input_level) then
        call read_rec(luin, cat, num, lev*100, gfld, iret)
        if (iret /= 0) call fail('fixture lacks a listed input level')
        npts = gfld%ngrdpts
        if (allocated(expected)) deallocate(expected)
        allocate(expected(npts)); expected = gfld%fld(1:npts)
        call gf_free(gfld)
      else
        ! nearest listed levels above (lower p) and below (higher p)
        pu = -1.d0; pl = 1.d9
        do n = 1, ninlevs
          if (inlevs(n) < lev .and. inlevs(n) > pu) pu = inlevs(n)
          if (inlevs(n) > lev .and. inlevs(n) < pl) pl = inlevs(n)
        enddo
        if (pu < 0.d0 .or. pl > 1.d8) call fail('no bracketing input levels')
        call read_rec(luin, cat, num, nint(pu)*100, gfld, iret)
        npts = gfld%ngrdpts
        if (allocated(upper)) deallocate(upper, lower, expected)
        allocate(upper(npts), lower(npts), expected(npts))
        upper = gfld%fld(1:npts); call gf_free(gfld)
        call read_rec(luin, cat, num, nint(pl)*100, gfld, iret)
        lower = gfld%fld(1:npts); call gf_free(gfld)
        expected = upper + (lower - upper) * (log(pout) - log(pu)) / (log(pl) - log(pu))

        ! physical sanity check against the real data at this level
        call read_rec(luin, cat, num, lev*100, gfld, iret)
        if (iret == 0) then
          if (allocated(truth)) deallocate(truth)
          allocate(truth(npts)); truth = gfld%fld(1:npts); call gf_free(gfld)
        endif
      endif

      call read_rec(luout, cat, num, lev*100, gfld, iret)
      if (iret /= 0) then
        write(*,*) 'missing output level ', lev
        call fail('vint output lacks an expected level')
      endif
      maxerr = max(maxerr, maxval(abs(gfld%fld(1:npts) - expected)))
      if (.not. is_input_level .and. allocated(truth)) then
        ratio = (sum(abs(gfld%fld(1:npts) - truth)) / npts) / (sum(abs(lower - upper)) / npts)
        maxratio = max(maxratio, ratio)
        write(*,'(a,i4,a,f9.3,a,f9.3,a,f6.3)') ' vint: level ', lev, ' |interp - real data|: max ', &
             maxval(abs(gfld%fld(1:npts) - truth)), '  mean ', sum(abs(gfld%fld(1:npts) - truth))/npts, &
             '  mean/gap-change ', ratio
        deallocate(truth)
      endif
      call gf_free(gfld)
    enddo

    write(*,'(a,f10.5)') ' vint: max |output - independent ln(p) interp/copy| = ', maxerr
    if (maxerr > tol_exact) call fail('vint output differs from ln(p) interpolation')
    if (maxratio > max_ratio) call fail('vint interpolation is physically implausible')
    write(*,*) 'PASS: vint'

  case default
    call fail('mode must be tave or vint')
  end select

contains

  ! Read the record with the given parameter category/number on the
  ! given isobaric level (Pa). No index file (lugi = 0).
  subroutine read_rec(lu, cat, num, lev_pa, gfld, iret)
    integer, intent(in) :: lu, cat, num, lev_pa
    type(gribfield), intent(out) :: gfld
    integer, intent(out) :: iret
    integer :: jids(200), jpdt(200), jgdt(200), k
    jids = -9999; jpdt = -9999; jgdt = -9999
    jpdt(1) = cat; jpdt(2) = num; jpdt(10) = 100; jpdt(12) = lev_pa
    ! jpdtn must be 0 (analysis/forecast template), NOT -1: a jpdtn of
    ! -1 tells getgb2 to ignore jpdt entirely and match any record.
    call getgb2(lu, 0, 0, 0, jids, 0, jpdt, -1, jgdt, .true., k, gfld, iret)
  end subroutine read_rec

  integer function count_records(lu)
    integer, intent(in) :: lu
    integer :: jids(200), jpdt(200), jgdt(200), k, iret, j
    type(gribfield) :: g
    count_records = 0
    do j = 0, 1000
      jids = -9999; jpdt = -9999; jgdt = -9999
      call getgb2(lu, 0, j, -1, jids, -1, jpdt, -1, jgdt, .false., k, g, iret)
      if (iret /= 0) exit
      count_records = count_records + 1
      call gf_free(g)
    enddo
  end function count_records

  subroutine fail(msg)
    character(*), intent(in) :: msg
    write(*,*) 'FAIL: ', msg
    stop 1
  end subroutine fail

end program check_sup_grib
