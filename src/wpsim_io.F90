module wpsim_io
!-----------------------------------------------------------------------
! Public umbrella module for wpsim_io
!-----------------------------------------------------------------------
  use wpsim_constants,  only: ip, i64, wp,                                      &
                              IPROJ_LATLON, IPROJ_MERCATOR,                     &
                              IPROJ_LAMBERT_CONFORMAL, IPROJ_GAUSSIAN,          &
                              IPROJ_POLAR_STEREOGRAPHIC,                        &
                              SWCORNER, CENTER, VERSION, EARTH_RADIUS,          &
                              XLVL_SURFACE, XLVL_MSLP,                          &
                              UNDEF_INT, UNDEF_REAL, MAX_FILENAME_LEN,          &
                              WPSIM_MODE_CLOSED, WPSIM_MODE_READ,               &
                              WPSIM_MODE_WRITE,                                 &
                              WPSIM_OK, WPSIM_EOF, WPSIM_ERR_IO,                &
                              WPSIM_ERR_FORMAT, WPSIM_ERR_INVALID_ARG,          &
                              WPSIM_ERR_STATE, WPSIM_ERR_NOT_FOUND
  use wpsim_projection, only: wpsim_proj
  use wpsim_fields,     only: wpsim_field, wpsim_field2d, wpsim_field3d,        &
                              wpsim_field3d_soil, wpsim_record
  use wpsim_files,       only: wpsim_file
  use wpsim_dataset_mod, only: wpsim_dataset, wpsim_index_entry
  use wpsim_interp_mod,  only: wpsim_interpolate
  implicit none

  public :: ip, i64, wp
  public :: IPROJ_LATLON, IPROJ_MERCATOR, IPROJ_LAMBERT_CONFORMAL,              &
            IPROJ_GAUSSIAN, IPROJ_POLAR_STEREOGRAPHIC
  public :: SWCORNER, CENTER, VERSION, EARTH_RADIUS, XLVL_SURFACE, XLVL_MSLP,   &
            UNDEF_INT, UNDEF_REAL, MAX_FILENAME_LEN
  public :: WPSIM_MODE_CLOSED, WPSIM_MODE_READ, WPSIM_MODE_WRITE
  public :: WPSIM_OK, WPSIM_EOF, WPSIM_ERR_IO, WPSIM_ERR_FORMAT,                &
            WPSIM_ERR_INVALID_ARG, WPSIM_ERR_STATE, WPSIM_ERR_NOT_FOUND
  public :: wpsim_proj
  public :: wpsim_field, wpsim_field2d, wpsim_field3d, wpsim_field3d_soil,      &
            wpsim_record
  public :: wpsim_file
  public :: wpsim_dataset, wpsim_index_entry
  public :: wpsim_interpolate
end module wpsim_io
