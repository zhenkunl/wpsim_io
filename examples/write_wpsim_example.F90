program write_wpsim_example
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  integer(ip), parameter   :: nx = 2_ip, ny = 3_ip, nz = 4_ip, nlayer = 4_ip
  type(wpsim_file)         :: im_file
  real(wp)                 :: a(nx, ny), b(nx, ny, nz), c(nx, ny, nlayer)
  type(wpsim_proj)         :: proj
  character(len=24)        :: date
  type(wpsim_field2d)      :: field2d
  type(wpsim_field3d)      :: field3d
  type(wpsim_field3d_soil) :: field3d_soil
  real(wp)                 :: levels(nz)
  character(len=6)         :: layers(nlayer)
  integer(ip)              :: stat
  character(len=256)       :: errmsg

  a = 0.1_wp
  b = 0.2_wp
  c = 0.3_wp
  date   = '2026-11-03_18'
  levels = [1000.0_wp, 925.0_wp, 850.0_wp, 700.0_wp]
  layers = ['000010', '010040', '040100', '100200']

  call proj%init(iproj=IPROJ_LATLON, startlat=90.0_wp, startlon=0.0_wp, &
                 deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call field2d%init('UU', date, a, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call field3d%init('HGT', date, b, levels, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call field3d_soil%init('ST', date, c, layers, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%open(dir='./', date=date, mode='w', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%write(proj, field2d, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%write(proj, field3d, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%write(proj, field3d_soil, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  write(output_unit, '(a, a)') 'Wrote WPS intermediate file: FILE:', trim(date)

contains

  subroutine check_status(code, msg)
    integer(ip),      intent(in) :: code
    character(len=*), intent(in) :: msg

    if (code /= WPSIM_OK) then
      write(error_unit, '(a, a)') 'Error: ', trim(msg)
      stop 1
    end if
  end subroutine check_status

end program write_wpsim_example
