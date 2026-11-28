program test_wpsim_io
  use iso_fortran_env, only: int8, int32, real32, error_unit, output_unit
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

  call test_real_sample_file(trim(sample_file))
  call test_all_five_projections_roundtrip()
  call test_fields_metadata_overrides_and_hdate()
  call test_lifecycle_and_error_handling()

  write(output_unit, '(a)') 'ALL wpsim_io UNIT TESTS PASSED.'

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

  subroutine test_real_sample_file(path)
    character(len=*), intent(in) :: path

    type(wpsim_file)         :: f
    type(wpsim_record), target :: rec
    type(wpsim_proj)         :: proj
    real(wp), allocatable    :: slab(:, :)
    real(wp), pointer        :: view(:, :)
    integer(ip), allocatable :: idx(:)
    integer(ip)              :: stat, n_all, n_stream, n_header
    logical                  :: eof
    character(len=256)       :: errmsg

    ! 1. Full read + indexed query
    call f%open(file=path, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open sample file: ' // trim(errmsg))
    call f%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read sample file: ' // trim(errmsg))

    n_all = f%num_records()
    call assert_true(n_all > 100_ip, 'sample file should have >100 records')

    call f%get_record(1_ip, rec, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'get_record(1)')
    call assert_true(rec%get_name() == 'PMSL', 'first record name == PMSL')
    call assert_true(rec%get_units() == 'Pa', 'first record units == Pa')
    call assert_true(rec%get_hdate() == '2013-08-11_00:00:00', 'first record hdate')
    call assert_true(rec%get_nx() == 360_ip .and. rec%get_ny() == 181_ip, 'first record dims 360x181')
    call assert_close(rec%get_xlvl(), 201300.0_wp, 1.0e-2_wp, 'PMSL xlvl')
    call assert_true(rec%has_slab(), 'first record has_slab')

    proj = rec%get_proj()
    call assert_true(proj%iproj == IPROJ_LATLON, 'sample iproj == 0')
    call assert_close(proj%startlat, 90.0_wp, 1.0e-4_wp, 'sample startlat')
    call assert_close(proj%deltalat, -1.0_wp, 1.0e-4_wp, 'sample deltalat')
    call assert_close(proj%deltalon, 1.0_wp, 1.0e-4_wp, 'sample deltalon')

    call rec%get_slab(slab, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'get_slab')
    call assert_true(size(slab, 1) == 360 .and. size(slab, 2) == 181, 'slab shape')
    call assert_close(slab(1, 1), 99104.1016_wp, 0.05_wp, 'PMSL DATA(1,1)')

    view => rec%slab_view()
    call assert_true(associated(view), 'slab_view associated')
    call assert_true(maxval(abs(view - slab)) <= 0.0_wp, 'slab_view matches get_slab')

    call f%find_records('SNOWH', idx, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 1, 'find SNOWH')
    call f%get_record(idx(1), rec, stat=stat)
    call assert_true(rec%get_units() == 'm', 'sample SNOWH units == m')

    call f%find_records('HGT', idx, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) > 10, 'find HGT levels')

    ! 2. Rewind + streaming read_next (with slab)
    call f%rewind(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'rewind sample')
    n_stream = 0_ip
    do
      call f%read_next(rec, eof=eof, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'streaming read_next: ' // trim(errmsg))
      if (eof) exit
      n_stream = n_stream + 1_ip
    end do
    call assert_true(n_stream == n_all, 'streaming count == read() count')

    ! 3. Rewind + metadata-only scan (read_slab=.false.)
    call f%rewind(stat=stat)
    call assert_true(stat == WPSIM_OK, 'rewind for metadata scan')
    n_header = 0_ip
    do
      call f%read_next(rec, eof=eof, stat=stat, errmsg=errmsg, read_slab=.false.)
      call assert_true(stat == WPSIM_OK, 'metadata-only read_next: ' // trim(errmsg))
      if (eof) exit
      call assert_true(.not. rec%has_slab(), 'metadata-only has_slab == false')
      view => rec%slab_view()
      call assert_true(.not. associated(view), 'metadata-only slab_view == null')
      n_header = n_header + 1_ip
      if (n_header == 1_ip) then
        call assert_true(rec%get_name() == 'PMSL', 'metadata-only first record PMSL')
      end if
    end do
    call assert_true(n_header == n_all, 'metadata-only count == read() count')

    call f%close(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'close sample file')
    write(output_unit, '(a, i0, a)') 'PASS: test_real_sample_file (', n_all, ' records verified)'
  end subroutine test_real_sample_file

  subroutine test_all_five_projections_roundtrip()
    character(len=*), parameter :: test_path = 'test_all_projs.wpsim'
    type(wpsim_file)         :: fw, fr
    type(wpsim_proj)         :: p_in(5), p_out
    type(wpsim_field2d)      :: fld
    type(wpsim_record)       :: rec
    real(wp)                 :: slab(3, 4)
    real(wp), allocatable    :: slab_out(:, :)
    integer(ip)              :: i, j, k, stat
    character(len=256)       :: errmsg

    do j = 1_ip, 4_ip
      do i = 1_ip, 3_ip
        slab(i, j) = real(i * 10_ip + j, wp) + 0.25_wp
      end do
    end do

    call p_in(1)%init(iproj=IPROJ_LATLON, startlat=90.0_wp, startlon=0.0_wp, &
                      deltalat=-0.5_wp, deltalon=0.5_wp, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init latlon proj')

    call p_in(2)%init(iproj=IPROJ_MERCATOR, startlat=10.0_wp, startlon=100.0_wp, &
                      dx=12.0_wp, dy=12.0_wp, truelat1=15.0_wp,                  &
                      is_wind_grid_rel=.true., startloc=CENTER, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init mercator proj')

    call p_in(3)%init(iproj=IPROJ_LAMBERT_CONFORMAL, startlat=30.0_wp, startlon=110.0_wp, &
                      dx=9.0_wp, dy=9.0_wp, xlonc=115.0_wp, truelat1=25.0_wp,             &
                      truelat2=45.0_wp, earth_rad=6370.0_wp, is_wind_grid_rel=.true., stat=stat)
    call assert_true(stat == WPSIM_OK, 'init lambert proj')

    call p_in(4)%init(iproj=IPROJ_GAUSSIAN, startlat=88.5_wp, startlon=0.0_wp, &
                      nlats=94.0_wp, deltalon=0.9375_wp, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init gaussian proj')

    call p_in(5)%init(iproj=IPROJ_POLAR_STEREOGRAPHIC, startlat=60.0_wp, startlon=-100.0_wp, &
                      dx=15.0_wp, dy=16.0_wp, xlonc=-95.0_wp, truelat1=60.0_wp,              &
                      is_wind_grid_rel=.true., startloc=CENTER, stat=stat)
    call assert_true(stat == WPSIM_OK, 'init polar stereographic proj')

    call fw%open(file=test_path, mode='w', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open(mode=w) projections file: ' // trim(errmsg))
    do k = 1_ip, 5_ip
      call fld%init('TT', '2026-11-03_18:00:00', slab + real(k, wp), xfcst=real(k * 3_ip, wp), stat=stat)
      call assert_true(stat == WPSIM_OK, 'init field for proj')
      call fw%write(p_in(k), fld, stat=stat, errmsg=errmsg)
      call assert_true(stat == WPSIM_OK, 'write proj record: ' // trim(errmsg))
    end do
    call fw%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close projections writer')

    call fr%open(file=test_path, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open projections reader')
    call fr%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read projections file: ' // trim(errmsg))
    call assert_true(fr%num_records() == 5_ip, '5 projection records read back')

    ! Verify Polar Stereographic (record 5) dx & dy specifically!
    call fr%get_record(5_ip, rec, stat=stat)
    call assert_true(stat == WPSIM_OK, 'get polar record')
    p_out = rec%get_proj()
    call assert_true(p_out%iproj == IPROJ_POLAR_STEREOGRAPHIC, 'polar iproj == 5')
    call assert_true(trim(p_out%startloc) == 'CENTER', 'polar startloc == CENTER')
    call assert_close(p_out%startlat, 60.0_wp, 1.0e-5_wp, 'polar startlat')
    call assert_close(p_out%startlon, -100.0_wp, 1.0e-5_wp, 'polar startlon')
    call assert_close(p_out%dx, 15.0_wp, 1.0e-5_wp, 'polar dx')
    call assert_close(p_out%dy, 16.0_wp, 1.0e-5_wp, 'polar dy')
    call assert_close(p_out%xlonc, -95.0_wp, 1.0e-5_wp, 'polar xlonc')
    call assert_close(p_out%truelat1, 60.0_wp, 1.0e-5_wp, 'polar truelat1')
    call assert_true(p_out%is_wind_grid_rel, 'polar is_wind_grid_rel')
    call assert_close(rec%get_xfcst(), 15.0_wp, 1.0e-5_wp, 'polar xfcst')

    call rec%get_slab(slab_out, stat=stat)
    call assert_true(stat == WPSIM_OK, 'polar get_slab')
    call assert_true(all(abs(slab_out - (slab + 5.0_wp)) < 1.0e-5_wp), 'polar slab exact values')

    ! Verify Lambert (record 3) and Gaussian (record 4)
    call fr%get_record(3_ip, rec, stat=stat)
    p_out = rec%get_proj()
    call assert_close(p_out%truelat2, 45.0_wp, 1.0e-5_wp, 'lambert truelat2')
    call assert_close(p_out%earth_radius, 6370.0_wp, 1.0e-4_wp, 'lambert earth_radius')

    call fr%get_record(4_ip, rec, stat=stat)
    p_out = rec%get_proj()
    call assert_close(p_out%nlats, 94.0_wp, 1.0e-5_wp, 'gaussian nlats')
    call assert_close(p_out%deltalon, 0.9375_wp, 1.0e-5_wp, 'gaussian deltalon')

    call fr%close(stat=stat)
    call delete_if_exists(test_path)
    write(output_unit, '(a)') 'PASS: test_all_five_projections_roundtrip'
  end subroutine test_all_five_projections_roundtrip

  subroutine test_fields_metadata_overrides_and_hdate()
    type(wpsim_file)         :: fw, fr
    type(wpsim_proj)         :: proj
    type(wpsim_field2d)      :: f_snowh, f_sst, f_sst_ovr, f_tt_ovr, f_custom
    type(wpsim_field3d)      :: f3d
    type(wpsim_field3d_soil) :: fsoil
    type(wpsim_record)       :: rec
    real(wp)                 :: s2(2, 2), s3(2, 2, 3), ss(2, 2, 2)
    real(wp)                 :: levels(3)
    character(len=6)         :: layers(2)
    integer(ip), allocatable :: idx(:)
    integer(ip)              :: stat
    character(len=256)       :: errmsg

    s2 = 1.5_wp
    s3(:, :, 1) = 10.0_wp
    s3(:, :, 2) = 20.0_wp
    s3(:, :, 3) = 30.0_wp
    ss(:, :, 1) = 280.0_wp
    ss(:, :, 2) = 285.0_wp
    levels = [100000.0_wp, 85000.0_wp, 50000.0_wp]
    layers = ['000010', '010040']

    ! Defaults fixes: SNOWH units='m', SST xlvl=200100
    call f_snowh%init('SNOWH', '2026-11-03_18', s2, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init SNOWH: ' // trim(errmsg))
    call assert_true(f_snowh%get_units() == 'm', 'SNOWH default units == m')
    call assert_true(f_snowh%get_hdate() == '2026-11-03_18:00:00', '13-char hdate auto-padded')

    call f_sst%init('SST', '2026-11-03_18:30', s2, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init SST: ' // trim(errmsg))
    call assert_close(f_sst%get_xlvl(), 200100.0_wp, 1.0e-3_wp, 'SST default xlvl == 200100')
    call assert_true(f_sst%get_hdate() == '2026-11-03_18:30:00', '16-char hdate auto-padded')

    ! Partial optional overrides
    call f_sst_ovr%init('SST', '2026-11-03_18', s2, xlvl=201300.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init SST override: ' // trim(errmsg))
    call assert_close(f_sst_ovr%get_xlvl(), 201300.0_wp, 1.0e-3_wp, 'partial xlvl override')
    call assert_true(f_sst_ovr%get_units() == 'K', 'partial override preserves units')
    call assert_true(f_sst_ovr%get_desc() == 'Sea surface temperature', 'partial override preserves desc')

    call f_tt_ovr%init('TT', '2026-11-03_18', s2, units='degC', xfcst=6.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init TT override: ' // trim(errmsg))
    call assert_true(f_tt_ovr%get_units() == 'degC', 'partial units override')
    call assert_close(f_tt_ovr%get_xlvl(), 200100.0_wp, 1.0e-3_wp, 'partial units preserves xlvl')
    call assert_close(f_tt_ovr%get_xfcst(), 6.0_wp, 1.0e-5_wp, 'xfcst stored')

    ! Unknown 2D field: allowed with xlvl (units/desc default empty)
    call f_custom%init('MYVAR', '2026-11-03_18', s2, xlvl=50000.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'unknown 2d with xlvl succeeds: ' // trim(errmsg))
    call assert_true(f_custom%get_units() == '' .and. f_custom%get_desc() == '', 'unknown 2d defaults empty units/desc')

    ! Unknown 2D field without xlvl: must fail cleanly
    call f_custom%init('MYVAR', '2026-11-03_18', s2, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'unknown 2d without xlvl fails with INVALID_ARG')

    ! Write via dir='./' (trailing slash normalization) + 3D + soil roundtrip
    call proj%init(iproj=IPROJ_LATLON, startlat=90.0_wp, startlon=0.0_wp, &
                   deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init proj: ' // trim(errmsg))
    call f3d%init('TT', '2026-11-03_18', s3, levels, xfcst=12.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init f3d: ' // trim(errmsg))
    call fsoil%init('ST', '2026-11-03_18', ss, layers, xfcst=12.0_wp, stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'init fsoil: ' // trim(errmsg))

    call fw%open(dir='./', date='2026-11-03_18', prefix='TESTFILE:', mode='W', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open(mode=W) with dir=./: ' // trim(errmsg))
    call fw%write(proj, f_snowh, stat=stat)
    call assert_true(stat == WPSIM_OK, 'write f_snowh')
    call fw%write(proj, f3d, stat=stat)
    call assert_true(stat == WPSIM_OK, 'write f3d')
    call fw%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close writer')

    ! Append soil records using mode='a'
    call fw%open(dir='./', date='2026-11-03_18', prefix='TESTFILE:', mode='a', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'open(mode=a) for append: ' // trim(errmsg))
    call fw%write(proj, fsoil, stat=stat)
    call assert_true(stat == WPSIM_OK, 'append fsoil')
    call fw%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close appender')

    call fr%open(dir='.', date='2026-11-03_18', prefix='TESTFILE:', mode='read', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'reopen with dir=.: ' // trim(errmsg))
    call fr%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read back 2d+3d+soil')
    call assert_true(fr%num_records() == 6_ip, '1 + 3 + 2 = 6 records')

    call fr%find_records('TT', idx, xlvl=85000.0_wp, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 1, 'find TT at 85000 Pa')
    call fr%get_record(idx(1), rec, stat=stat)
    call assert_close(rec%get_xfcst(), 12.0_wp, 1.0e-5_wp, '3d xfcst preserved')

    call fr%find_records('ST010040', idx, stat=stat)
    call assert_true(stat == WPSIM_OK .and. size(idx) == 1, 'find soil ST010040')
    call fr%get_record(idx(1), rec, stat=stat)
    call assert_true(rec%get_units() == 'K', 'soil units K')
    call assert_close(rec%get_xfcst(), 12.0_wp, 1.0e-5_wp, 'soil xfcst preserved')

    call fr%close(stat=stat)
    call delete_if_exists('TESTFILE:2026-11-03_18')
    write(output_unit, '(a)') 'PASS: test_fields_metadata_overrides_and_hdate'
  end subroutine test_fields_metadata_overrides_and_hdate

  subroutine test_lifecycle_and_error_handling()
    character(len=*), parameter :: empty_path   = 'test_empty.wpsim'
    character(len=*), parameter :: badver_path  = 'test_badver.wpsim'
    character(len=*), parameter :: trunc_path   = 'test_trunc.wpsim'
    character(len=*), parameter :: badtail_path = 'test_badtail.wpsim'

    type(wpsim_file)         :: f
    type(wpsim_proj)         :: proj
    type(wpsim_field2d)      :: f2d
    type(wpsim_field3d)      :: f3d
    type(wpsim_field3d_soil) :: fsoil
    type(wpsim_record)       :: rec
    real(wp)                 :: s2(2, 2), s3(2, 2, 2)
    integer(ip)              :: stat
    logical                  :: eof
    integer                  :: u
    integer(int8)            :: badver_bytes(12), trunc_bytes(10), badtail_bytes(12)
    character(len=256)       :: errmsg

    s2 = 1.0_wp
    s3 = 2.0_wp

    ! 1. Missing file & invalid open mode
    call f%open(file='does_not_exist_12345.wpsim', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_NOT_FOUND, 'missing file returns NOT_FOUND')
    call f%open(file=empty_path, mode='x', stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'invalid open mode returns INVALID_ARG')

    ! 2. Empty file: open + close without read, then open + read + print + read_next
    open(newunit=u, file=empty_path, access='stream', form='unformatted', status='replace')
    close(unit=u)

    call f%open(file=empty_path, stat=stat)
    call assert_true(stat == WPSIM_OK, 'open empty file')
    call f%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'close without read does not crash')
    call f%close(stat=stat)
    call assert_true(stat == WPSIM_OK, 'double close is safe no-op')

    call f%open(file=empty_path, stat=stat)
    call f%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_OK, 'read empty file succeeds')
    call assert_true(f%num_records() == 0_ip, 'empty file has 0 records')
    call f%print(stat=stat)
    call assert_true(stat == WPSIM_OK, 'print empty file safe')
    call f%print(n=0_ip, stat=stat)
    call assert_true(stat == WPSIM_OK, 'print(n=0) safe')
    call f%rewind(stat=stat)
    call f%read_next(rec, eof=eof, stat=stat)
    call assert_true(stat == WPSIM_OK .and. eof, 'read_next on empty file sets eof')

    ! Wrong-mode operations & out-of-bounds get_record
    call proj%init(iproj=IPROJ_LATLON, startlat=0.0_wp, startlon=0.0_wp, deltalat=1.0_wp, deltalon=1.0_wp, stat=stat)
    call f2d%init('TT', '2026-11-03_18', s2, stat=stat)
    call f%write(proj, f2d, stat=stat)
    call assert_true(stat == WPSIM_ERR_STATE, 'write on read-mode file returns ERR_STATE')
    call f%get_record(1_ip, rec, stat=stat)
    call assert_true(stat == WPSIM_ERR_STATE, 'out-of-bounds get_record returns ERR_STATE')
    call f%close(stat=stat)

    ! 3. Bad version (version = 4 in big-endian: marker=4, val=4, marker=4)
    badver_bytes = [0_int8, 0_int8, 0_int8, 4_int8, &
                    0_int8, 0_int8, 0_int8, 4_int8, &
                    0_int8, 0_int8, 0_int8, 4_int8]
    open(newunit=u, file=badver_path, access='stream', form='unformatted', status='replace')
    write(u) badver_bytes
    close(unit=u)
    call f%open(file=badver_path, stat=stat)
    call f%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_FORMAT, 'version=4 returns ERR_FORMAT')
    call f%close(stat=stat)

    ! 4. Bad trailing marker (marker=4, val=5, marker=8)
    badtail_bytes = [0_int8, 0_int8, 0_int8, 4_int8, &
                     0_int8, 0_int8, 0_int8, 5_int8, &
                     0_int8, 0_int8, 0_int8, 8_int8]
    open(newunit=u, file=badtail_path, access='stream', form='unformatted', status='replace')
    write(u) badtail_bytes
    close(unit=u)
    call f%open(file=badtail_path, stat=stat)
    call f%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_FORMAT, 'bad trailing marker returns ERR_FORMAT')
    call f%close(stat=stat)

    ! 5. Truncated record (10 bytes instead of 12)
    trunc_bytes = [0_int8, 0_int8, 0_int8, 4_int8, &
                   0_int8, 0_int8, 0_int8, 5_int8, &
                   0_int8, 0_int8]
    open(newunit=u, file=trunc_path, access='stream', form='unformatted', status='replace')
    write(u) trunc_bytes
    close(unit=u)
    call f%open(file=trunc_path, stat=stat)
    call f%read(stat=stat, errmsg=errmsg)
    call assert_true(stat == WPSIM_ERR_FORMAT, 'truncated record returns ERR_FORMAT')
    call f%close(stat=stat)

    ! 6. Constructor validation errors without abort
    call proj%init(iproj=99_ip, startlat=0.0_wp, startlon=0.0_wp, stat=stat)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'invalid iproj=99 returns INVALID_ARG')

    call proj%init(iproj=IPROJ_POLAR_STEREOGRAPHIC, startlat=60.0_wp, startlon=0.0_wp, &
                   xlonc=0.0_wp, truelat1=60.0_wp, stat=stat)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'polar proj missing dx/dy returns INVALID_ARG')

    call f3d%init('TT', '2026-11-03_18', s3, levels=[1000.0_wp], stat=stat)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'mismatched levels(:) returns INVALID_ARG')

    call fsoil%init('ST', '2026-11-03_18', s3, layers=['000010'], stat=stat)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'mismatched layers(:) returns INVALID_ARG')

    call fsoil%init('SOILM', '2026-11-03_18', s3, layers=['000010', '010040'], stat=stat)
    call assert_true(stat == WPSIM_ERR_INVALID_ARG, 'soil name > 9 chars returns INVALID_ARG')

    call delete_if_exists(empty_path)
    call delete_if_exists(badver_path)
    call delete_if_exists(trunc_path)
    call delete_if_exists(badtail_path)
    write(output_unit, '(a)') 'PASS: test_lifecycle_and_error_handling'
  end subroutine test_lifecycle_and_error_handling

end program test_wpsim_io
