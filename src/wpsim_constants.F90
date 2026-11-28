module wpsim_constants
!-----------------------------------------------------------------------
! Constants, fixed-width kinds, error codes, and error helpers for wpsim_io
!-----------------------------------------------------------------------
  use iso_fortran_env, only: int8, int32, int64, real32
  implicit none
  private

  ! Fixed-width kinds matching WPS Intermediate Format v5 & C ABI (int32_t / float)
  integer, parameter, public :: i8  = int8
  integer, parameter, public :: ip  = int32
  integer, parameter, public :: i64 = int64
  integer, parameter, public :: wp  = real32

  ! Map projection codes (WPS Intermediate Format v5)
  integer(ip), parameter, public :: IPROJ_LATLON              = 0_ip
  integer(ip), parameter, public :: IPROJ_MERCATOR            = 1_ip
  integer(ip), parameter, public :: IPROJ_LAMBERT_CONFORMAL   = 3_ip
  integer(ip), parameter, public :: IPROJ_GAUSSIAN            = 4_ip
  integer(ip), parameter, public :: IPROJ_POLAR_STEREOGRAPHIC = 5_ip

  ! Start locations
  character(len=8), parameter, public :: SWCORNER = 'SWCORNER'
  character(len=8), parameter, public :: CENTER   = 'CENTER  '

  ! Format constants
  integer(ip), parameter, public :: VERSION          = 5_ip
  real(wp),    parameter, public :: EARTH_RADIUS     = 6371.229_wp ! km
  real(wp),    parameter, public :: XLVL_SURFACE     = 200100.0_wp
  real(wp),    parameter, public :: XLVL_MSLP        = 201300.0_wp
  integer(ip), parameter, public :: UNDEF_INT        = 999_ip
  real(wp),    parameter, public :: UNDEF_REAL       = 999.0_wp
  integer,     parameter, public :: MAX_FILENAME_LEN = 1024

  ! File modes
  integer(ip), parameter, public :: WPSIM_MODE_CLOSED = 0_ip
  integer(ip), parameter, public :: WPSIM_MODE_READ   = 1_ip
  integer(ip), parameter, public :: WPSIM_MODE_WRITE  = 2_ip

  ! Status / error codes
  integer(ip), parameter, public :: WPSIM_OK              =  0_ip
  integer(ip), parameter, public :: WPSIM_EOF             =  1_ip
  integer(ip), parameter, public :: WPSIM_ERR_IO          = -1_ip
  integer(ip), parameter, public :: WPSIM_ERR_FORMAT      = -2_ip
  integer(ip), parameter, public :: WPSIM_ERR_INVALID_ARG = -3_ip
  integer(ip), parameter, public :: WPSIM_ERR_STATE       = -4_ip
  integer(ip), parameter, public :: WPSIM_ERR_NOT_FOUND   = -5_ip

  public :: wpsim_set_ok
  public :: wpsim_handle_error

contains

  pure subroutine wpsim_set_ok(stat, errmsg)
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    if (present(stat)) stat = WPSIM_OK
    if (present(errmsg)) errmsg = ''
  end subroutine wpsim_set_ok

  subroutine wpsim_handle_error(code, msg, stat, errmsg)
    integer(ip),      intent(in)            :: code
    character(len=*), intent(in)            :: msg
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    if (present(stat)) then
      stat = code
      if (present(errmsg)) errmsg = msg
    else
      if (present(errmsg)) errmsg = msg
      error stop 'wpsim_io ERROR: ' // trim(msg)
    end if
  end subroutine wpsim_handle_error

end module wpsim_constants
