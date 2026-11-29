program interp_wpsim_example
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  character(len=*), parameter  :: f0_path = 'EXINT:2026-11-03_00'
  character(len=*), parameter  :: f6_path = 'EXINT:2026-11-03_06'
  character(len=*), parameter  :: f3_path = 'EXINT:2026-11-03_03'
  character(len=13), parameter :: hourly(5) = &
    ['2026-11-03_01', '2026-11-03_02', '2026-11-03_03', '2026-11-03_04', '2026-11-03_05']

  type(wpsim_file)      :: f
  type(wpsim_dataset)   :: ds
  type(wpsim_proj)      :: proj
  type(wpsim_field2d)   :: f2d
  type(wpsim_record)    :: rec
  real(wp)              :: s0(3, 2), s6(3, 2)
  real(wp), allocatable :: slab(:, :), pmsl_t(:, :, :)
  character(len=24), allocatable :: hdates(:)
  integer(ip)           :: stat
  character(len=256)    :: errmsg

  call proj%init(iproj=IPROJ_LATLON, startlat=35.0_wp, startlon=115.0_wp, &
                 deltalat=-0.5_wp, deltalon=0.5_wp, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  ! 1. Create two endpoint intermediate files (00Z and 06Z)
  s0 = 100000.0_wp
  call f%open(file=f0_path, mode='w', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f2d%init('PMSL', '2026-11-03_00', s0, xfcst=0.0_wp, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%write(proj, f2d, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  s6 = 100600.0_wp
  call f%open(file=f6_path, mode='w', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f2d%init('PMSL', '2026-11-03_06', s6, xfcst=6.0_wp, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%write(proj, f2d, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  ! 2. Interpolate a single midpoint file (03Z)
  call wpsim_interpolate(f0_path, f6_path, '2026-11-03_03', out_file=f3_path, &
                         stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call f%open(file=f3_path, mode='r', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%read(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call f%get_record(1_ip, rec, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call rec%get_slab(slab, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, a, a, f8.2, a, f10.2)') 'Single interp ', rec%get_hdate(), &
    ' xfcst=', rec%get_xfcst(), ' PMSL(1,1)=', slab(1, 1)
  call f%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  ! 3. Batch-interpolate 5 hourly files (01Z..05Z) in one pass
  call wpsim_interpolate(f0_path, f6_path, hourly, out_dir='./', prefix='EXINT:', &
                         date_len=13_ip, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call ds%open(dir='./', dates=hourly, prefix='EXINT:', mode='r', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  call ds%read_field2d_series('PMSL', pmsl_t, hdates, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, i0, a, f10.2, a, f10.2)') 'Batch hourly count=', size(hdates), &
    ' 01Z=', pmsl_t(1, 1, 1), ' 05Z=', pmsl_t(1, 1, 5)
  call ds%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

contains

  subroutine check_status(code, msg)
    integer(ip),      intent(in) :: code
    character(len=*), intent(in) :: msg

    if (code /= WPSIM_OK) then
      write(error_unit, '(a, a)') 'Error: ', trim(msg)
      stop 1
    end if
  end subroutine check_status

end program interp_wpsim_example
