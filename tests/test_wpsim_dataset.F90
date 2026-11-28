program test_wpsim_dataset
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  character(len=1024) :: sample_file
  integer             :: argc, arg_len, arg_stat

  argc = command_argument_count()
  if (argc >= 1) then
    call get_command_argument(1, sample_file, length=arg_len, status=arg_stat)
    if (arg_stat /= 0 .or. arg_len == 0) then
      write(error_unit, '(a)') 'FAIL: invalid sample file argument'
      stop 1
    end if
  else
    sample_file = 'data/FILE:2013-08-11_00'
  end if

  call test_sample_3d_assembly(trim(sample_file))
  call test_multifile_routed_write_and_3d_4d_read()
  call test_multiprefix_and_error_handling()

  write(output_unit, '(a)') 'ALL wpsim_dataset UNIT TESTS PASSED.'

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

  subroutine test_sample_3d_assembly(path)
    character(len=*), intent(in) :: path

    type(wpsim_dataset)   :: ds
    type(wpsim_proj)      :: proj
    real(wp), allocatable :: tt3d(:, :, :), tt3d_all(:, :, :), hgt3d(:, :, :)
    real(wp), allocatable :: levels(:), levels_all(:), hgt_levels(:)
    integer(ip)           :: stat, k
    character(len=256)    :: errmsg

    call ds%open(files=[path], mode='r', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open single-file dataset: ' // trim(errmsg))

    call ds%index(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'index sample dataset: ' // trim(errmsg))
    call assert_true(ds%num_records() == 162_ip, 'sample dataset has 162 indexed records')

    ! TT in sample has both 2m surface (200100) and pressure levels
    call ds%read_field3d('TT', tt3d, levels, proj=proj, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field3d TT excluding surface: ' // trim(errmsg))
    call assert_true(size(tt3d, 1) == 360 .and. size(tt3d, 2) == 181, 'TT 3D horizontal dims')
    call assert_true(all(levels < 200000.0_wp), 'default read_field3d excludes special levels >= 200000')
    do k = 2_ip, int(size(levels), ip)
      call assert_true(levels(k - 1_ip) > levels(k), 'levels sorted descending (bottom-up)')
    end do
    call assert_true(proj%iproj == IPROJ_LATLON, 'sample proj returned')

    call ds%read_field3d('TT', tt3d_all, levels_all, include_special_levels=.true., &
                         stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field3d TT including surface')
    call assert_true(size(levels_all) == size(levels) + 1, 'include_special_levels adds 200100 surface TT')
    call assert_close(levels_all(1), XLVL_SURFACE, 1.0e-2_wp, 'top of descending list with special level is 200100')

    call ds%read_field3d('HGT', hgt3d, hgt_levels, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. size(hgt_levels) > 10, 'read_field3d HGT')

    call ds%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close sample dataset')
    write(output_unit, '(a, i0, a)') 'PASS: test_sample_3d_assembly (TT levels=', size(levels), ')'
  end subroutine test_sample_3d_assembly

  subroutine test_multifile_routed_write_and_3d_4d_read()
    integer(ip), parameter :: nx = 3_ip, ny = 2_ip, nz = 3_ip, nt = 3_ip
    character(len=13), parameter :: dates_short(nt) = ['2026-11-03_00', '2026-11-03_06', '2026-11-03_12']
    real(wp),          parameter :: plevs_in(nz)    = [85000.0_wp, 100000.0_wp, 50000.0_wp]
    real(wp),          parameter :: plevs_desc(nz)  = [100000.0_wp, 85000.0_wp, 50000.0_wp]

    type(wpsim_dataset) :: dw, dr
    type(wpsim_proj)    :: proj, proj_out
    type(wpsim_field2d) :: f2d
    type(wpsim_field3d) :: f3d
    type(wpsim_record)  :: rec
    type(wpsim_index_entry) :: entry

    real(wp) :: s2(nx, ny), s3(nx, ny, nz)
    real(wp), allocatable :: pmsl_series(:, :, :), tt2m_series(:, :, :)
    real(wp), allocatable :: tt3d(:, :, :), tt3d_custom(:, :, :), tt4d(:, :, :, :), tt4d_sub(:, :, :, :)
    real(wp), allocatable :: levels(:), levels_sub(:)
    character(len=24), allocatable :: hdates(:), hdates_sub(:)
    character(len=MAX_FILENAME_LEN), allocatable :: written(:)
    integer(ip), allocatable :: idx(:)
    integer(ip) :: t, k, stat, nstream
    logical     :: eof
    character(len=256) :: errmsg

    call proj%init(iproj=IPROJ_LATLON, startlat=40.0_wp, startlon=110.0_wp, &
                   deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init proj')

    ! 1. Write 3 time steps with OUT-OF-ORDER interleaved variable loops
    call dw%open(dir='./', prefix='DS:', date_len=13_ip, mode='w', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open dataset writer: ' // trim(errmsg))

    ! Pass 1: write 2m TT (xlvl=200100) for t=1,2,3
    do t = 1_ip, nt
      s2 = 280.0_wp + real(t, wp)
      call f2d%init('TT', dates_short(t), s2, stat=stat)
      call assert_true(stat == WPSIM_OK, 'init 2m TT')
      call dw%write(proj, f2d, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'write 2m TT: ' // trim(errmsg))
    end do

    ! Pass 2: write 3D TT in reverse time order (re-opening earlier files in append mode!)
    do t = nt, 1_ip, -1_ip
      do k = 1_ip, nz
        ! Value encodes (pressure level in hPa) + time index * 0.1
        s3(:, :, k) = plevs_in(k) * 0.01_wp + real(t, wp) * 0.1_wp
      end do
      call f3d%init('TT', dates_short(t), s3, plevs_in, stat=stat)
      call assert_true(stat == WPSIM_OK, 'init 3D TT')
      call dw%write(proj, f3d, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'write 3D TT: ' // trim(errmsg))
    end do

    ! Pass 3: write PMSL for t=1,2,3
    do t = 1_ip, nt
      s2 = 101000.0_wp + real(t * 100_ip, wp)
      call f2d%init('PMSL', dates_short(t), s2, stat=stat)
      call dw%write(proj, f2d, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'write PMSL: ' // trim(errmsg))
    end do

    call assert_true(dw%num_written_files() == 3_ip, '3 output files routed')
    call dw%get_written_files(written, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(written) == 3, 'get_written_files size 3')
    call dw%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close dataset writer')

    ! 2. Open all 3 files via dir + dates(:) + prefix
    call dr%open(dir='.', dates=dates_short, prefix='DS:', mode='r', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open dataset reader: ' // trim(errmsg))
    call assert_true(dr%num_files() == 3_ip, 'dataset has 3 files')

    ! 3. Cross-file streaming read_next (15 total records = 3 * (1 + 3 + 1))
    nstream = 0_ip
    do
      call dr%read_next(rec, eof=eof, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'dataset read_next: ' // trim(errmsg))
      if (eof) exit
      nstream = nstream + 1_ip
    end do
    call assert_true(nstream == 15_ip, 'cross-file streaming read all 15 records')

    ! 4. Lazy offset indexing + random get_record + find_records
    call dr%index(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. dr%num_records() == 15_ip, 'index found 15 records')
    call dr%get_index_entry(1_ip, entry, stat=stat)
    call assert_true(stat == WPSIM_OK .and. entry%file_idx == 1_ip .and. entry%byte_offset == 1_i64, &
                     'first index entry file_idx=1 offset=1')

    call dr%find_records('TT', idx, hdate='2026-11-03_06', stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 4, 'TT at 06Z has 4 records (1 sfc + 3 plev)')
    call dr%find_records('TT', idx, hdate='2026-11-03_06', xlvl=85000.0_wp, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 1, 'TT at 06Z 85000 Pa unique')
    call dr%get_record(idx(1), rec, stat=stat)
    call assert_true(stat == WPSIM_OK .and. rec%get_name() == 'TT', 'random get_record by offset')

    ! 5. 2-D time series assembly: (nx, ny, nt)
    call dr%read_field2d_series('PMSL', pmsl_series, hdates, proj=proj_out, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field2d_series PMSL: ' // trim(errmsg))
    call assert_true(size(pmsl_series, 1) == nx .and. size(pmsl_series, 2) == ny .and. size(pmsl_series, 3) == nt, &
                     'PMSL series shape (3,2,3)')
    call assert_true(trim(hdates(1)) == '2026-11-03_00:00:00' .and. trim(hdates(3)) == '2026-11-03_12:00:00', &
                     'PMSL series hdates sorted ascending')
    do t = 1_ip, nt
      call assert_close(pmsl_series(1, 1, t), 101000.0_wp + real(t * 100_ip, wp), 1.0e-2_wp, 'PMSL series value')
    end do

    ! 2m TT series with explicit xlvl=XLVL_SURFACE
    call dr%read_field2d_series('TT', tt2m_series, hdates, xlvl=XLVL_SURFACE, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field2d_series 2m TT')
    do t = 1_ip, nt
      call assert_close(tt2m_series(2, 2, t), 280.0_wp + real(t, wp), 1.0e-4_wp, '2m TT series value')
    end do

    ! Ambiguous 2-D series without xlvl must fail cleanly
    call dr%read_field2d_series('TT', tt2m_series, hdates, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'ambiguous TT 2D series without xlvl returns INVALID_ARG')

    ! 6. 3-D single-time assembly: (nx, ny, nz)
    call dr%read_field3d('TT', tt3d, levels, hdate='2026-11-03_06', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field3d TT at 06Z: ' // trim(errmsg))
    call assert_true(size(tt3d, 3) == nz, '3D TT excludes 200100 by default')
    do k = 1_ip, nz
      call assert_close(levels(k), plevs_desc(k), 1.0e-2_wp, '3D TT levels descending')
      call assert_close(tt3d(1, 1, k), plevs_desc(k) * 0.01_wp + 0.2_wp, 1.0e-3_wp, '3D TT value at 06Z')
    end do

    ! Custom target_levels order preserved strictly
    call dr%read_field3d('TT', tt3d_custom, levels_sub, hdate='2026-11-03_06', &
                         target_levels=[50000.0_wp, 100000.0_wp], stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. size(levels_sub) == 2, 'custom target_levels')
    call assert_close(tt3d_custom(1, 1, 1), 500.2_wp, 1.0e-3_wp, 'custom target_levels(1)=50000')
    call assert_close(tt3d_custom(1, 1, 2), 1000.2_wp, 1.0e-3_wp, 'custom target_levels(2)=100000')

    ! 7. 4-D full atmospheric assembly: (nx, ny, nz, nt)
    call dr%read_field4d('TT', tt4d, levels, hdates, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read_field4d TT: ' // trim(errmsg))
    call assert_true(size(tt4d, 1) == nx .and. size(tt4d, 2) == ny .and. &
                     size(tt4d, 3) == nz .and. size(tt4d, 4) == nt, '4D TT shape (3,2,3,3)')
    do t = 1_ip, nt
      do k = 1_ip, nz
        call assert_close(tt4d(2, 1, k, t), plevs_desc(k) * 0.01_wp + real(t, wp) * 0.1_wp, &
                          1.0e-3_wp, '4D TT exact value')
      end do
    end do

    ! 4-D with explicit subset of target_levels and target_hdates
    call dr%read_field4d('TT', tt4d_sub, levels_sub, hdates_sub,         &
                         target_levels=[50000.0_wp, 85000.0_wp],         &
                         target_hdates=['2026-11-03_12', '2026-11-03_00'], &
                         stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. size(tt4d_sub, 3) == 2 .and. size(tt4d_sub, 4) == 2, &
                     '4D TT subset shape')
    call assert_close(tt4d_sub(1, 1, 1, 1), 500.3_wp, 1.0e-3_wp, '4D subset (50000 Pa, 12Z)')
    call assert_close(tt4d_sub(1, 1, 2, 2), 850.1_wp, 1.0e-3_wp, '4D subset (85000 Pa, 00Z)')

    call dr%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close dataset reader')

    do t = 1_ip, size(written)
      call delete_if_exists(trim(written(t)))
    end do
    write(output_unit, '(a)') 'PASS: test_multifile_routed_write_and_3d_4d_read'
  end subroutine test_multifile_routed_write_and_3d_4d_read

  subroutine test_multiprefix_and_error_handling()
    type(wpsim_dataset) :: ds_sfc, ds_pl, ds_all, ds_err
    type(wpsim_proj)    :: proj
    type(wpsim_field2d) :: f2d
    type(wpsim_field3d) :: f3d
    real(wp)            :: s2(2, 2), s3(2, 2, 2)
    real(wp), allocatable :: tt3d(:, :, :), levels(:)
    integer(ip), allocatable :: idx(:)
    integer(ip)         :: stat
    character(len=256)  :: errmsg

    s2 = 101325.0_wp
    s3(:, :, 1) = 290.0_wp
    s3(:, :, 2) = 270.0_wp

    call proj%init(iproj=IPROJ_LATLON, startlat=30.0_wp, startlon=120.0_wp, &
                   deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat)

    ! Write SFC: and PL: split files (common WPS fg_name pattern)
    call ds_sfc%open(dir='.', prefix='SFC:', mode='w', stat=stat)
    call f2d%init('PMSL', '2026-11-04_00', s2, stat=stat)
    call ds_sfc%write(proj, f2d, stat=stat)
    call ds_sfc%close(stat=stat)

    call ds_pl%open(dir='.', prefix='PL:', mode='w', stat=stat)
    call f3d%init('TT', '2026-11-04_00', s3, [100000.0_wp, 50000.0_wp], stat=stat)
    call ds_pl%write(proj, f3d, stat=stat)
    call ds_pl%close(stat=stat)

    ! Read combined multi-prefix dataset
    call ds_all%open(dir='.', dates=['2026-11-04_00'], &
                     prefixes=[character(len=4) :: 'SFC:', 'PL:'], &
                     mode='r', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. ds_all%num_files() == 2_ip, 'open multi-prefix dataset')
    call ds_all%find_records('PMSL', idx, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 1, 'find PMSL in multi-prefix dataset')
    call ds_all%read_field3d('TT', tt3d, levels, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK .and. size(levels) == 2, 'read_field3d TT in multi-prefix dataset')

    ! Requesting non-existent level fails cleanly with NOT_FOUND
    call ds_all%read_field3d('TT', tt3d, levels, target_levels=[70000.0_wp], stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_NOT_FOUND, 'missing target level returns NOT_FOUND')
    call ds_all%close(stat=stat)

    ! Error checks on open
    call ds_err%open(files=['no_such_file_999.wpsim'], mode='r', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_NOT_FOUND, 'missing file returns NOT_FOUND')
    call ds_err%open(dir='.', mode='x', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'invalid mode returns INVALID_ARG')
    call ds_err%open(dir='.', mode='w', date_len=10_ip, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'invalid date_len returns INVALID_ARG')

    call delete_if_exists('SFC:2026-11-04_00')
    call delete_if_exists('PL:2026-11-04_00')
    write(output_unit, '(a)') 'PASS: test_multiprefix_and_error_handling'
  end subroutine test_multiprefix_and_error_handling

end program test_wpsim_dataset
