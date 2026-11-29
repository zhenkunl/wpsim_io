program dataset_wpsim_example
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  integer(ip), parameter :: nx = 4_ip, ny = 3_ip, nz = 3_ip, nt = 3_ip
  character(len=13), parameter :: dates(nt) = ['2026-11-03_00', '2026-11-03_06', '2026-11-03_12']
  real(wp),          parameter :: levels_in(nz) = [100000.0_wp, 85000.0_wp, 50000.0_wp]

  type(wpsim_dataset)            :: dw, dr
  type(wpsim_proj)               :: proj
  type(wpsim_field2d)            :: f2d
  type(wpsim_field3d)            :: f3d
  real(wp)                       :: s2(nx, ny), s3(nx, ny, nz)
  real(wp), allocatable          :: pmsl_t(:, :, :), tt3d(:, :, :), tt4d(:, :, :, :)
  real(wp), allocatable          :: levels(:)
  character(len=24), allocatable :: hdates(:)
  integer(ip)                    :: t, k, stat
  character(len=256)             :: errmsg

  call proj%init(iproj=IPROJ_LATLON, startlat=40.0_wp, startlon=110.0_wp, &
                 deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  ! 1. Write multiple timestamps using hdate-routed wpsim_dataset
  call dw%open(dir='./', prefix='EXDS:', date_len=13_ip, mode='w', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  do t = 1_ip, nt
    s2 = 101000.0_wp + real(t * 100_ip, wp)
    call f2d%init('PMSL', dates(t), s2, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)
    call dw%write(proj, f2d, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)

    ! 2-m temperature (surface level 200100)
    s2 = 285.0_wp + real(t, wp)
    call f2d%init('TT', dates(t), s2, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)
    call dw%write(proj, f2d, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)

    ! 3-D pressure-level temperature
    do k = 1_ip, nz
      s3(:, :, k) = 290.0_wp - real(k * 10_ip, wp) + real(t, wp)
    end do
    call f3d%init('TT', dates(t), s3, levels_in, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)
    call dw%write(proj, f3d, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)
  end do

  write(output_unit, '(a, i0)') 'Dataset files written: ', dw%num_written_files()
  call dw%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  ! 2. Open multi-file dataset, build lazy byte-offset index, and assemble 2D-series / 3D / 4D arrays
  call dr%open(dir='./', dates=dates, prefix='EXDS:', mode='r', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call dr%index(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, i0)') 'Indexed records across all files: ', dr%num_records()

  call dr%read_field2d_series('PMSL', pmsl_t, hdates, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, 3(i0, 1x), a, g0)') 'PMSL series shape (nx,ny,nt): ', &
    size(pmsl_t, 1), size(pmsl_t, 2), size(pmsl_t, 3), ' t=1 val=', pmsl_t(1, 1, 1)

  ! Default read_field3d excludes surface TT (xlvl=200100) and returns pressure levels bottom-up
  call dr%read_field3d('TT', tt3d, levels, hdate='2026-11-03_06', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, 3(i0, 1x), a, f10.1)') 'TT 3D shape (nx,ny,nz): ', &
    size(tt3d, 1), size(tt3d, 2), size(tt3d, 3), ' lowest level(Pa)=', levels(1)

  call dr%read_field4d('TT', tt4d, levels, hdates, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)
  write(output_unit, '(a, 4(i0, 1x), a, g0)') 'TT 4D shape (nx,ny,nz,nt): ', &
    size(tt4d, 1), size(tt4d, 2), size(tt4d, 3), size(tt4d, 4), ' tt4d(1,1,1,3)=', tt4d(1, 1, 1, 3)

  call dr%close(stat=stat, errmsg=errmsg)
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

end program dataset_wpsim_example
