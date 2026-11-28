module wpsim_projection
!-----------------------------------------------------------------------
! Map projection metadata type and validation for WPS Intermediate v5
!-----------------------------------------------------------------------
  use wpsim_constants, only: ip, wp,                                             &
                             IPROJ_LATLON, IPROJ_MERCATOR,                       &
                             IPROJ_LAMBERT_CONFORMAL, IPROJ_GAUSSIAN,            &
                             IPROJ_POLAR_STEREOGRAPHIC,                          &
                             SWCORNER, CENTER, EARTH_RADIUS, UNDEF_INT,          &
                             UNDEF_REAL, WPSIM_OK, WPSIM_ERR_INVALID_ARG,        &
                             wpsim_set_ok, wpsim_handle_error
  implicit none
  private

  public :: wpsim_proj

  type :: wpsim_proj
    integer(ip)      :: iproj            = UNDEF_INT
    real(wp)         :: nlats            = UNDEF_REAL
    real(wp)         :: startlat         = UNDEF_REAL
    real(wp)         :: startlon         = UNDEF_REAL
    real(wp)         :: deltalat         = UNDEF_REAL
    real(wp)         :: deltalon         = UNDEF_REAL
    real(wp)         :: dx               = UNDEF_REAL
    real(wp)         :: dy               = UNDEF_REAL
    real(wp)         :: xlonc            = UNDEF_REAL
    real(wp)         :: truelat1         = UNDEF_REAL
    real(wp)         :: truelat2         = UNDEF_REAL
    real(wp)         :: earth_radius     = EARTH_RADIUS
    logical          :: is_wind_grid_rel = .false.
    character(len=8) :: startloc         = SWCORNER
  contains
    procedure, public, pass(self) :: init     => init_proj
    procedure, public, pass(self) :: validate => validate_proj
  end type wpsim_proj

  interface wpsim_proj
    module procedure constructor
  end interface wpsim_proj

contains

  subroutine init_proj(self, iproj, startlat, startlon, nlats, deltalat, deltalon, &
                       dx, dy, xlonc, truelat1, truelat2, earth_rad,               &
                       is_wind_grid_rel, startloc, stat, errmsg)
    class(wpsim_proj), intent(out)          :: self
    integer(ip),       intent(in)           :: iproj
    real(wp),          intent(in)           :: startlat
    real(wp),          intent(in)           :: startlon
    real(wp),          intent(in), optional :: nlats
    real(wp),          intent(in), optional :: deltalat
    real(wp),          intent(in), optional :: deltalon
    real(wp),          intent(in), optional :: dx
    real(wp),          intent(in), optional :: dy
    real(wp),          intent(in), optional :: xlonc
    real(wp),          intent(in), optional :: truelat1
    real(wp),          intent(in), optional :: truelat2
    real(wp),          intent(in), optional :: earth_rad
    logical,           intent(in), optional :: is_wind_grid_rel
    character(len=*),  intent(in), optional :: startloc
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    character(len=8) :: loc_norm

    call wpsim_set_ok(stat, errmsg)

    self%iproj            = iproj
    self%startlat         = startlat
    self%startlon         = startlon
    self%nlats            = UNDEF_REAL
    self%deltalat         = UNDEF_REAL
    self%deltalon         = UNDEF_REAL
    self%dx               = UNDEF_REAL
    self%dy               = UNDEF_REAL
    self%xlonc            = UNDEF_REAL
    self%truelat1         = UNDEF_REAL
    self%truelat2         = UNDEF_REAL
    self%earth_radius     = EARTH_RADIUS
    self%is_wind_grid_rel = .false.
    self%startloc         = SWCORNER

    if (present(nlats))            self%nlats            = nlats
    if (present(deltalat))         self%deltalat         = deltalat
    if (present(deltalon))         self%deltalon         = deltalon
    if (present(dx))               self%dx               = dx
    if (present(dy))               self%dy               = dy
    if (present(xlonc))            self%xlonc            = xlonc
    if (present(truelat1))         self%truelat1         = truelat1
    if (present(truelat2))         self%truelat2         = truelat2
    if (present(earth_rad))        self%earth_radius     = earth_rad
    if (present(is_wind_grid_rel)) self%is_wind_grid_rel = is_wind_grid_rel

    if (present(startloc)) then
      if (len_trim(startloc) > 8) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'startloc must be "SWCORNER" or "CENTER".', stat, errmsg)
        return
      end if
      loc_norm = adjustl(startloc)
      if (trim(loc_norm) /= trim(SWCORNER) .and. trim(loc_norm) /= trim(CENTER)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Invalid startloc "' // trim(startloc) // '": expected "SWCORNER" or "CENTER".', stat, errmsg)
        return
      end if
      self%startloc = loc_norm
    end if

    if (self%earth_radius <= 0.0_wp) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'earth_radius must be positive.', stat, errmsg)
      return
    end if

    select case (iproj)
    case (IPROJ_LATLON)
      if (.not. present(deltalat) .or. .not. present(deltalon)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Lat/Lon projection (iproj=0) requires deltalat and deltalon.', stat, errmsg)
        return
      end if
    case (IPROJ_MERCATOR)
      if (.not. present(dx) .or. .not. present(dy) .or. .not. present(truelat1)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Mercator projection (iproj=1) requires dx, dy, and truelat1.', stat, errmsg)
        return
      end if
    case (IPROJ_LAMBERT_CONFORMAL)
      if (.not. present(dx) .or. .not. present(dy) .or. .not. present(xlonc) .or. &
          .not. present(truelat1) .or. .not. present(truelat2)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Lambert conformal projection (iproj=3) requires dx, dy, xlonc, truelat1, and truelat2.', stat, errmsg)
        return
      end if
    case (IPROJ_GAUSSIAN)
      if (.not. present(nlats) .or. .not. present(deltalon)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Gaussian projection (iproj=4) requires nlats and deltalon.', stat, errmsg)
        return
      end if
      if (nlats <= 0.0_wp) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Gaussian projection (iproj=4) requires nlats > 0.', stat, errmsg)
        return
      end if
    case (IPROJ_POLAR_STEREOGRAPHIC)
      if (.not. present(dx) .or. .not. present(dy) .or. &
          .not. present(xlonc) .or. .not. present(truelat1)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Polar stereographic projection (iproj=5) requires dx, dy, xlonc, and truelat1.', stat, errmsg)
        return
      end if
    case default
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Unsupported map projection code (supported: 0, 1, 3, 4, 5).', stat, errmsg)
      return
    end select
  end subroutine init_proj

  subroutine validate_proj(self, stat, errmsg)
    class(wpsim_proj), intent(in)            :: self
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)

    if (trim(self%startloc) /= trim(SWCORNER) .and. trim(self%startloc) /= trim(CENTER)) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Invalid projection startloc "' // trim(self%startloc) // '".', stat, errmsg)
      return
    end if

    if (self%earth_radius <= 0.0_wp) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Projection earth_radius must be positive.', stat, errmsg)
      return
    end if

    select case (self%iproj)
    case (IPROJ_LATLON, IPROJ_MERCATOR, IPROJ_LAMBERT_CONFORMAL, &
          IPROJ_GAUSSIAN, IPROJ_POLAR_STEREOGRAPHIC)
      ! Valid projection code
    case default
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Unsupported map projection code in wpsim_proj.', stat, errmsg)
      return
    end select
  end subroutine validate_proj

  function constructor(iproj, startlat, startlon, nlats, deltalat, deltalon, &
                       dx, dy, xlonc, truelat1, truelat2, earth_rad,         &
                       is_wind_grid_rel, startloc) result(proj)
    integer(ip),      intent(in)           :: iproj
    real(wp),         intent(in)           :: startlat
    real(wp),         intent(in)           :: startlon
    real(wp),         intent(in), optional :: nlats
    real(wp),         intent(in), optional :: deltalat
    real(wp),         intent(in), optional :: deltalon
    real(wp),         intent(in), optional :: dx
    real(wp),         intent(in), optional :: dy
    real(wp),         intent(in), optional :: xlonc
    real(wp),         intent(in), optional :: truelat1
    real(wp),         intent(in), optional :: truelat2
    real(wp),         intent(in), optional :: earth_rad
    logical,          intent(in), optional :: is_wind_grid_rel
    character(len=*), intent(in), optional :: startloc

    type(wpsim_proj)                       :: proj

    call proj%init(iproj=iproj, startlat=startlat, startlon=startlon,           &
                   nlats=nlats, deltalat=deltalat, deltalon=deltalon,           &
                   dx=dx, dy=dy, xlonc=xlonc, truelat1=truelat1,                &
                   truelat2=truelat2, earth_rad=earth_rad,                      &
                   is_wind_grid_rel=is_wind_grid_rel, startloc=startloc)
  end function constructor

end module wpsim_projection
