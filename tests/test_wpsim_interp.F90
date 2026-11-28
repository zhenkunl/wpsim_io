program test_wpsim_interp
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  call test_single_and_leap_year_interp()
  call test_batch_hourly_interp_and_4d_readback()
  call test_strict_vs_intersection_and_errors()

  write(output_unit, '(a)') 'ALL wpsim_interp UNIT TESTS PASSED.'

contains

  subroutine assert_true(cond, msg)
    logical,          intent(in) :: cond
    character(len=*), intent(in) :: msg
    if (.not. cond) then
      write(error_unit, '(a, a)') 'ASSERTION FAILED: ', trim(msg)
      stop 1
    end if
  end subroutine assert_true

  subroutine assert_close(a, b, tol, msg)
    real(wp),         intent(in) :: a, b, tol
    character(len=*), intent(in) :: msg
    if (abs(a - b) > tol) then
      write(error_unit, '(a, a, a, g0, a, g0)') 'ASSERTION FAILED: ', trim(msg), &
        ' got=', a, ' expected=', b
      stop 1
    end if
  end subroutine assert_close

  subroutine delete_if_exists(path)
    character(len=*), intent(in) :: path
    logical :: exist
    integer :: u, ios
    inquire(file=trim(path), exist=exist)
    if (exist) then
      open(newunit=u, file=trim(path), status='old', iostat=ios)
      if (ios == 0) close(unit=u, status='delete', iostat=ios)
    end if
  end subroutine delete_if_exists

  subroutine test_single_and_leap_year_interp()
    ! 2024 is a leap year: 2024-02-28_18 to 2024-03-01_06 spans 36 hours across Feb 29.
    ! 2024-02-29_12 is exactly 18 hours from start => w = 0.5!
    character(len=*), parameter :: f1_path  = 'interp_leap_t1.wpsim'
    character(len=*), parameter :: f2_path  = 'interp_leap_t2.wpsim'
    character(len=*), parameter :: out_path = 'interp_leap_mid.wpsim'
    character(len=*), parameter :: rev_path = 'interp_leap_rev.wpsim'

    type(wpsim_file)    :: fw, fr
    type(wpsim_proj)    :: proj
    type(wpsim_field2d) :: f_pmsl, f_tt2m
    type(wpsim_field3d) :: f_tt3d
    type(wpsim_record)  :: rec
    real(wp)            :: s2_a(3, 2), s2_b(3, 2), s3_a(3, 2, 2), s3_b(3, 2, 2)
    real(wp), allocatable :: slab(:, :)
    integer(ip), allocatable :: idx(:)
    integer(ip)         :: stat
    character(len=256)  :: errmsg

    call proj%init(iproj=IPROJ_LATLON, startlat=45.0_wp, startlon=100.0_wp, &
                   deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init proj')

    ! Write file 1 at 2024-02-28_18: order = PMSL, TT(2m), TT(3D)
    s2_a = 100000.0_wp
    s3_a(:, :, 1) = 280.0_wp
    s3_a(:, :, 2) = 250.0_wp
    call fw%open(file=f1_path, mode='w', stat=stat)
    call f_pmsl%init('PMSL', '2024-02-28_18', s2_a, xfcst=0.0_wp, stat=stat)
    call f_tt2m%init('TT',   '2024-02-28_18', s2_a - 99720.0_wp, xfcst=0.0_wp, stat=stat) ! 280 K
    call f_tt3d%init('TT',   '2024-02-28_18', s3_a, [85000.0_wp, 50000.0_wp], xfcst=0.0_wp, stat=stat)
    call fw%write(proj, f_pmsl, stat=stat)
    call fw%write(proj, f_tt2m, stat=stat)
    call fw%write(proj, f_tt3d, stat=stat)
    call fw%close(stat=stat)

    ! Write file 2 at 2024-03-01_06 in DIFFERENT record order: TT(3D reversed levels), PMSL, TT(2m)
    s2_b = 102000.0_wp
    s3_b(:, :, 1) = 270.0_wp ! 50000 Pa
    s3_b(:, :, 2) = 300.0_wp ! 85000 Pa
    call fw%open(file=f2_path, mode='w', stat=stat)
    call f_tt3d%init('TT',   '2024-03-01_06', s3_b, [50000.0_wp, 85000.0_wp], xfcst=36.0_wp, stat=stat)
    call f_pmsl%init('PMSL', '2024-03-01_06', s2_b, xfcst=36.0_wp, stat=stat)
    call f_tt2m%init('TT',   '2024-03-01_06', s2_b - 101700.0_wp, xfcst=36.0_wp, stat=stat) ! 300 K
    call fw%write(proj, f_tt3d, stat=stat)
    call fw%write(proj, f_pmsl, stat=stat)
    call fw%write(proj, f_tt2m, stat=stat)
    call fw%close(stat=stat)

    ! Interpolate to 2024-02-29_12 (exact midpoint w = 0.5)
    call wpsim_interpolate(f1_path, f2_path, '2024-02-29_12', out_file=out_path, &
                           stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'leap-year midpoint interp: ' // trim(errmsg))

    call fr%open(file=out_path, mode='r', stat=stat)
    call fr%read(stat=stat)
    call assert_true(stat == WPSIM_OK .and. fr%num_records() == 4_ip, '4 interpolated records')

    call fr%find_records('PMSL', idx, stat=stat)
    call assert_true(size(idx) == 1, 'find PMSL')
    call fr%get_record(idx(1), rec, stat=stat)
    call assert_true(rec%get_hdate() == '2024-02-29_12:00:00', 'interpolated hdate normalized')
    call assert_close(rec%get_xfcst(), 18.0_wp, 1.0e-4_wp, 'interpolated xfcst == 18.0')
    call rec%get_slab(slab, stat=stat)
    call assert_close(slab(1, 1), 101000.0_wp, 1.0e-2_wp, 'PMSL midpoint == 101000')

    call fr%find_records('TT', idx, xlvl=XLVL_SURFACE, stat=stat)
    call fr%get_record(idx(1), rec, stat=stat)
    call rec%get_slab(slab, stat=stat)
    call assert_close(slab(2, 2), 290.0_wp, 1.0e-4_wp, '2m TT midpoint == 290 K')

    call fr%find_records('TT', idx, xlvl=85000.0_wp, stat=stat)
    call fr%get_record(idx(1), rec, stat=stat)
    call rec%get_slab(slab, stat=stat)
    call assert_close(slab(1, 1), 290.0_wp, 1.0e-4_wp, '850 hPa TT midpoint (order-independent) == 290 K')

    call fr%find_records('TT', idx, xlvl=50000.0_wp, stat=stat)
    call fr%get_record(idx(1), rec, stat=stat)
    call rec%get_slab(slab, stat=stat)
    call assert_close(slab(1, 1), 260.0_wp, 1.0e-4_wp, '500 hPa TT midpoint (order-independent) == 260 K')
    call fr%close(stat=stat)

    ! Reverse endpoint order (f2 first, f1 second) should produce identical numeric results
    call wpsim_interpolate(f2_path, f1_path, '2024-02-29_12', out_file=rev_path, &
                           stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'reversed endpoint interp: ' // trim(errmsg))
    call fr%open(file=rev_path, mode='r', stat=stat)
    call fr%read(stat=stat)
    call fr%find_records('PMSL', idx, stat=stat)
    call fr%get_record(idx(1), rec, stat=stat)
    call rec%get_slab(slab, stat=stat)
    call assert_close(slab(1, 1), 101000.0_wp, 1.0e-2_wp, 'reversed endpoint PMSL == 101000')
    call fr%close(stat=stat)

    call delete_if_exists(f1_path)
    call delete_if_exists(f2_path)
    call delete_if_exists(out_path)
    call delete_if_exists(rev_path)
    write(output_unit, '(a)') 'PASS: test_single_and_leap_year_interp'
  end subroutine test_single_and_leap_year_interp

  subroutine test_batch_hourly_interp_and_4d_readback()
    character(len=*), parameter :: f0_path = 'INTERP:2026-11-03_00'
    character(len=*), parameter :: f6_path = 'INTERP:2026-11-03_06'
    character(len=13), parameter :: targets(5) = &
      ['2026-11-03_01', '2026-11-03_02', '2026-11-03_03', '2026-11-03_04', '2026-11-03_05']

    type(wpsim_file)      :: fw
    type(wpsim_dataset)   :: ds
    type(wpsim_proj)      :: proj
    type(wpsim_field3d)   :: f3d
    real(wp)              :: s0(2, 2, 2), s6(2, 2, 2)
    real(wp), allocatable :: tt4d(:, :, :, :), levels(:)
    character(len=24), allocatable :: hdates(:)
    integer(ip)           :: t, stat
    character(len=256)    :: errmsg

    call proj%init(iproj=IPROJ_LATLON, startlat=35.0_wp, startlon=115.0_wp, &
                   deltalat=-0.5_wp, deltalon=0.5_wp, stat=stat)

    s0(:, :, 1) = 280.0_wp ! 100000 Pa
    s0(:, :, 2) = 260.0_wp ! 50000 Pa
    s6(:, :, 1) = 286.0_wp ! +1 K/hr
    s6(:, :, 2) = 266.0_wp ! +1 K/hr

    call fw%open(file=f0_path, mode='w', stat=stat)
    call f3d%init('TT', '2026-11-03_00', s0, [100000.0_wp, 50000.0_wp], stat=stat)
    call fw%write(proj, f3d, stat=stat)
    call fw%close(stat=stat)

    call fw%open(file=f6_path, mode='w', stat=stat)
    call f3d%init('TT', '2026-11-03_06', s6, [100000.0_wp, 50000.0_wp], stat=stat)
    call fw%write(proj, f3d, stat=stat)
    call fw%close(stat=stat)

    ! Generate 5 hourly intermediate files in one batch call
    call wpsim_interpolate(f0_path, f6_path, targets, out_dir='.', prefix='INTERP:', &
                           date_len=13_ip, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'batch hourly interp: ' // trim(errmsg))

    ! Read back all 5 interpolated files via wpsim_dataset%read_field4d
    call ds%open(dir='.', dates=targets, prefix='INTERP:', mode='r', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open interpolated hourly dataset')
    call ds%read_field4d('TT', tt4d, levels, hdates, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field4d interpolated hourly TT: ' // trim(errmsg))
    call assert_true(size(tt4d, 3) == 2 .and. size(tt4d, 4) == 5, '4D shape (2,2,2,5)')

    do t = 1_ip, 5_ip
      call assert_close(tt4d(1, 1, 1, t), 280.0_wp + real(t, wp), 1.0e-3_wp, 'hourly 1000 hPa TT')
      call assert_close(tt4d(2, 2, 2, t), 260.0_wp + real(t, wp), 1.0e-3_wp, 'hourly 500 hPa TT')
    end do
    call ds%close(stat=stat)

    call delete_if_exists(f0_path)
    call delete_if_exists(f6_path)
    do t = 1_ip, 5_ip
      call delete_if_exists('INTERP:' // targets(t))
    end do
    write(output_unit, '(a)') 'PASS: test_batch_hourly_interp_and_4d_readback'
  end subroutine test_batch_hourly_interp_and_4d_readback

  subroutine test_strict_vs_intersection_and_errors()
    character(len=*), parameter :: fa_path   = 'interp_err_a.wpsim'
    character(len=*), parameter :: fb_path   = 'interp_err_b.wpsim'
    character(len=*), parameter :: fdim_path = 'interp_err_dim.wpsim'
    character(len=*), parameter :: out_path  = 'interp_err_out.wpsim'

    type(wpsim_file)    :: fw, fr
    type(wpsim_proj)    :: proj
    type(wpsim_field2d) :: f1, f2
    real(wp)            :: s2(2, 2), s3(3, 3)
    integer(ip)         :: stat
    character(len=256)  :: errmsg

    s2 = 100.0_wp
    s3 = 200.0_wp
    call proj%init(iproj=IPROJ_LATLON, startlat=0.0_wp, startlon=0.0_wp, &
                   deltalat=1.0_wp, deltalon=1.0_wp, stat=stat)

    ! File A: PMSL at 00Z
    call fw%open(file=fa_path, mode='w', stat=stat)
    call f1%init('PMSL', '2026-11-03_00', s2, stat=stat)
    call fw%write(proj, f1, stat=stat)
    call fw%close(stat=stat)

    ! File B: PMSL + extra SKINTEMP at 06Z
    call fw%open(file=fb_path, mode='w', stat=stat)
    call f1%init('PMSL',     '2026-11-03_06', s2 + 60.0_wp, stat=stat)
    call f2%init('SKINTEMP', '2026-11-03_06', s2 + 10.0_wp, stat=stat)
    call fw%write(proj, f1, stat=stat)
    call fw%write(proj, f2, stat=stat)
    call fw%close(stat=stat)

    ! File C: different grid dimensions (3x3) at 06Z
    call fw%open(file=fdim_path, mode='w', stat=stat)
    call f1%init('PMSL', '2026-11-03_06', s3, stat=stat)
    call fw%write(proj, f1, stat=stat)
    call fw%close(stat=stat)

    ! 1. strict=.true. (default) rejects extra unmatched record in file2
    call wpsim_interpolate(fa_path, fb_path, '2026-11-03_03', out_file=out_path, &
                           stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_NOT_FOUND, 'strict mode rejects extra record')

    ! 2. strict=.false. interpolates common intersection (PMSL only)
    call wpsim_interpolate(fa_path, fb_path, '2026-11-03_03', out_file=out_path, &
                           strict=.false., stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'non-strict mode interpolates intersection: ' // trim(errmsg))
    call fr%open(file=out_path, mode='r', stat=stat)
    call fr%read(stat=stat)
    call assert_true(fr%num_records() == 1_ip, 'intersection output has 1 record')
    call fr%close(stat=stat)

    ! 3. Extrapolation rejected
    call wpsim_interpolate(fa_path, fb_path, '2026-11-03_09', out_file=out_path, &
                           strict=.false., stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'extrapolation date returns INVALID_ARG')

    ! 4. Identical endpoint times rejected
    call wpsim_interpolate(fa_path, fa_path, '2026-11-03_00', out_file=out_path, &
                           stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'identical endpoint times returns INVALID_ARG')

    ! 5. Invalid non-leap calendar date (2025-02-29) rejected
    call wpsim_interpolate(fa_path, fb_path, '2025-02-29_00', out_file=out_path, &
                           strict=.false., stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'invalid non-leap date 2025-02-29 returns INVALID_ARG')

    ! 6. Grid dimension mismatch rejected
    call wpsim_interpolate(fa_path, fdim_path, '2026-11-03_03', out_file=out_path, &
                           stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_FORMAT, 'grid dims mismatch returns ERR_FORMAT')

    call delete_if_exists(fa_path)
    call delete_if_exists(fb_path)
    call delete_if_exists(fdim_path)
    call delete_if_exists(out_path)
    write(output_unit, '(a)') 'PASS: test_strict_vs_intersection_and_errors'
  end subroutine test_strict_vs_intersection_and_errors

end program test_wpsim_interp
