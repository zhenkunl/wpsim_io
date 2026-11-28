module wpsim_fields
!-----------------------------------------------------------------------
! Field types, WPS Intermediate Format v5 records, and stream I/O
!-----------------------------------------------------------------------
  use iso_fortran_env, only: output_unit
  use wpsim_constants, only: ip, i64, wp, VERSION, XLVL_SURFACE, XLVL_MSLP,       &
                             IPROJ_LATLON, IPROJ_MERCATOR,                        &
                             IPROJ_LAMBERT_CONFORMAL, IPROJ_GAUSSIAN,             &
                             IPROJ_POLAR_STEREOGRAPHIC,                           &
                             SWCORNER, CENTER,                                    &
                             WPSIM_OK, WPSIM_EOF, WPSIM_ERR_IO, WPSIM_ERR_FORMAT, &
                             WPSIM_ERR_INVALID_ARG, WPSIM_ERR_STATE,              &
                             wpsim_set_ok, wpsim_handle_error
  use wpsim_projection, only: wpsim_proj
  use wpsim_stream_io,  only: stream_read_rec_begin, stream_read_rec_end,         &
                              stream_write_rec_begin, stream_write_rec_end,       &
                              stream_read_int32, stream_write_int32,              &
                              stream_read_real32, stream_write_real32,            &
                              stream_read_logical, stream_write_logical,          &
                              stream_read_chars, stream_write_chars,              &
                              stream_read_slab, stream_skip_slab_and_end,         &
                              stream_write_slab
  implicit none
  private

  public :: wpsim_field
  public :: wpsim_field2d
  public :: wpsim_field3d
  public :: wpsim_field3d_soil
  public :: wpsim_record

  type, abstract :: wpsim_field
    private
    integer(ip)       :: version    = VERSION
    integer(ip)       :: nx         = 0_ip
    integer(ip)       :: ny         = 0_ip
    real(wp)          :: xfcst      = 0.0_wp
    character(len=9)  :: field      = ''
    character(len=24) :: hdate      = ''
    character(len=25) :: units      = ''
    character(len=32) :: map_source = ''
    character(len=46) :: desc       = ''
  contains
    procedure, public, pass(self) :: get_version    => field_get_version
    procedure, public, pass(self) :: get_nx         => field_get_nx
    procedure, public, pass(self) :: get_ny         => field_get_ny
    procedure, public, pass(self) :: get_xfcst      => field_get_xfcst
    procedure, public, pass(self) :: get_name       => field_get_name
    procedure, public, pass(self) :: get_hdate      => field_get_hdate
    procedure, public, pass(self) :: get_units      => field_get_units
    procedure, public, pass(self) :: get_map_source => field_get_map_source
    procedure, public, pass(self) :: get_desc       => field_get_desc
  end type wpsim_field

  type, extends(wpsim_field) :: wpsim_field2d
    private
    real(wp)              :: xlvl = XLVL_SURFACE
    real(wp), allocatable :: slab(:, :)
  contains
    procedure, public, pass(self) :: init      => init_field2d
    procedure, public, pass(self) :: get_xlvl  => field2d_get_xlvl
    procedure, public, pass(self) :: has_slab  => field2d_has_slab
    procedure, public, pass(self) :: get_slab  => field2d_get_slab
    procedure, public, pass(self) :: slab_view => field2d_slab_view
  end type wpsim_field2d

  type, extends(wpsim_field) :: wpsim_field3d
    private
    integer(ip)           :: nz = 0_ip
    real(wp), allocatable :: levels(:)
    real(wp), allocatable :: slab(:, :, :)
  contains
    procedure, public, pass(self) :: init     => init_field3d
    procedure, public, pass(self) :: get_nz   => field3d_get_nz
    procedure, public, pass(self) :: tofields => field3d_to_field2d
  end type wpsim_field3d

  type, extends(wpsim_field) :: wpsim_field3d_soil
    private
    real(wp)                      :: xlvl = XLVL_SURFACE
    integer(ip)                   :: nz   = 0_ip
    character(len=9), allocatable :: name(:)
    real(wp), allocatable         :: slab(:, :, :)
  contains
    procedure, public, pass(self) :: init     => init_field3d_soil
    procedure, public, pass(self) :: get_nz   => field3d_soil_get_nz
    procedure, public, pass(self) :: tofields => field3d_soil_to_field2d
  end type wpsim_field3d_soil

  type :: wpsim_record
    private
    type(wpsim_proj)    :: proj
    type(wpsim_field2d) :: field
  contains
    procedure, public, pass(self) :: init           => init_record
    procedure, public, pass(self) :: read           => read_record
    procedure, public, pass(self) :: write          => write_record
    procedure, public, pass(self) :: print          => print_record
    procedure, public, pass(self) :: get_proj       => record_get_proj
    procedure, public, pass(self) :: get_field      => record_get_field
    procedure, public, pass(self) :: get_version    => record_get_version
    procedure, public, pass(self) :: get_nx         => record_get_nx
    procedure, public, pass(self) :: get_ny         => record_get_ny
    procedure, public, pass(self) :: get_xlvl       => record_get_xlvl
    procedure, public, pass(self) :: get_xfcst      => record_get_xfcst
    procedure, public, pass(self) :: get_name       => record_get_name
    procedure, public, pass(self) :: get_hdate      => record_get_hdate
    procedure, public, pass(self) :: get_units      => record_get_units
    procedure, public, pass(self) :: get_map_source => record_get_map_source
    procedure, public, pass(self) :: get_desc       => record_get_desc
    procedure, public, pass(self) :: has_slab       => record_has_slab
    procedure, public, pass(self) :: get_slab       => record_get_slab
    procedure, public, pass(self) :: slab_view      => record_slab_view
  end type wpsim_record

  interface wpsim_field2d
    module procedure wpsim_field2d_constructor
  end interface wpsim_field2d

  interface wpsim_field3d
    module procedure wpsim_field3d_constructor
  end interface wpsim_field3d

  interface wpsim_field3d_soil
    module procedure wpsim_field3d_soil_constructor
  end interface wpsim_field3d_soil

contains

  !---------------------------------------------------------------------
  ! Internal helpers: hdate normalization & built-in metadata defaults
  !---------------------------------------------------------------------

  subroutine normalize_hdate(input_date, hdate_out, stat, errmsg)
    character(len=*), intent(in)            :: input_date
    character(len=24), intent(out)          :: hdate_out
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer :: dlen

    call wpsim_set_ok(stat, errmsg)
    hdate_out = ''
    dlen = len_trim(input_date)

    if (dlen == 0 .or. dlen > 24) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'hdate must be non-empty and at most 24 characters.', stat, errmsg)
      return
    end if

    if (dlen == 13) then
      if (input_date(5:5) == '-' .and. input_date(8:8) == '-' .and. input_date(11:11) == '_') then
        hdate_out = input_date(1:13) // ':00:00'
        return
      end if
    else if (dlen == 16) then
      if (input_date(5:5) == '-' .and. input_date(8:8) == '-' .and. &
          input_date(11:11) == '_' .and. input_date(14:14) == ':') then
        hdate_out = input_date(1:16) // ':00'
        return
      end if
    end if

    hdate_out = input_date(1:dlen)
  end subroutine normalize_hdate

  pure subroutine lookup_field2d_defaults(name, found, xlvl, units, desc)
    character(len=*),  intent(in)  :: name
    logical,           intent(out) :: found
    real(wp),          intent(out) :: xlvl
    character(len=25), intent(out) :: units
    character(len=46), intent(out) :: desc

    found = .true.
    xlvl  = XLVL_SURFACE
    units = ''
    desc  = ''

    select case (trim(name))
    case ('PSFC')
      units = 'Pa'
      desc  = 'Surface pressure'
      xlvl  = XLVL_SURFACE
    case ('PMSL')
      units = 'Pa'
      desc  = 'Mean sea-level pressure'
      xlvl  = XLVL_MSLP
    case ('SKINTEMP')
      units = 'K'
      desc  = 'Skin temperature'
      xlvl  = XLVL_SURFACE
    case ('SOILHGT')
      units = 'm'
      desc  = 'Soil height'
      xlvl  = XLVL_SURFACE
    case ('TT')
      units = 'K'
      desc  = '2-meter air temperature'
      xlvl  = XLVL_SURFACE
    case ('RH')
      units = '%'
      desc  = '2-meter relative humidity'
      xlvl  = XLVL_SURFACE
    case ('SPECHUMD')
      units = 'kg kg-1'
      desc  = '2-meter specific humidity'
      xlvl  = XLVL_SURFACE
    case ('UU')
      units = 'm s-1'
      desc  = '10-meter wind u-component'
      xlvl  = XLVL_SURFACE
    case ('VV')
      units = 'm s-1'
      desc  = '10-meter wind v-component'
      xlvl  = XLVL_SURFACE
    case ('LANDSEA')
      units = 'fraction'
      desc  = 'Land sea mask'
      xlvl  = XLVL_SURFACE
    case ('SST')
      units = 'K'
      desc  = 'Sea surface temperature'
      xlvl  = XLVL_SURFACE
    case ('SEAICE')
      units = 'fraction'
      desc  = 'Sea-ice-fraction'
      xlvl  = XLVL_SURFACE
    case ('SNOW')
      units = 'kg m-2'
      desc  = 'Water equivalent of Accum snow depth'
      xlvl  = XLVL_SURFACE
    case ('SNOWH')
      units = 'm'
      desc  = 'Physical Snow Depth'
      xlvl  = XLVL_SURFACE
    case ('TAVGSFC')
      units = 'K'
      desc  = 'Daily mean of surface air temperature'
      xlvl  = XLVL_SURFACE
    case default
      found = .false.
    end select
  end subroutine lookup_field2d_defaults

  pure subroutine lookup_field3d_defaults(name, found, units, desc)
    character(len=*),  intent(in)  :: name
    logical,           intent(out) :: found
    character(len=25), intent(out) :: units
    character(len=46), intent(out) :: desc

    found = .true.
    units = ''
    desc  = ''

    select case (trim(name))
    case ('TT')
      units = 'K'
      desc  = '3-d air temperature'
    case ('RH')
      units = '%'
      desc  = '3-d relative humidity'
    case ('SPECHUMD')
      units = 'kg kg-1'
      desc  = '3-d specific humidity'
    case ('UU')
      units = 'm s-1'
      desc  = '3-d wind u-component'
    case ('VV')
      units = 'm s-1'
      desc  = '3-d wind v-component'
    case ('HGT')
      units = 'm'
      desc  = '3-d geopotential height'
    case ('PRESSURE')
      units = 'Pa'
      desc  = '3-d pressure'
    case default
      found = .false.
    end select
  end subroutine lookup_field3d_defaults

  pure subroutine lookup_soil_defaults(name, found, units, desc)
    character(len=*),  intent(in)  :: name
    logical,           intent(out) :: found
    character(len=25), intent(out) :: units
    character(len=46), intent(out) :: desc

    found = .true.
    units = ''
    desc  = ''

    select case (trim(name))
    case ('SM')
      units = 'm3 m-3'
      desc  = 'Soil moisture'
    case ('ST')
      units = 'K'
      desc  = 'Soil temperature'
    case ('SOILM')
      units = 'kg m-3'
      desc  = 'Soil moisture'
    case ('SOILT')
      units = 'K'
      desc  = 'Soil temperature'
    case default
      found = .false.
    end select
  end subroutine lookup_soil_defaults

  !---------------------------------------------------------------------
  ! Field initializers & constructors
  !---------------------------------------------------------------------

  subroutine init_field2d(self, field, hdate, slab, xlvl, units, map_source, desc, xfcst, stat, errmsg)
    class(wpsim_field2d), intent(out)          :: self
    character(len=*),     intent(in)           :: field
    character(len=*),     intent(in)           :: hdate
    real(wp),             intent(in)           :: slab(:, :)
    real(wp),             intent(in), optional :: xlvl
    character(len=*),     intent(in), optional :: units
    character(len=*),     intent(in), optional :: map_source
    character(len=*),     intent(in), optional :: desc
    real(wp),             intent(in), optional :: xfcst
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip)       :: nx, ny, lstat
    logical           :: found
    real(wp)          :: def_xlvl
    character(len=25) :: def_units
    character(len=46) :: def_desc
    character(len=24) :: norm_date
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (len_trim(field) == 0 .or. len_trim(field) > 9) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Field name must be non-empty and at most 9 characters: "' // trim(field) // '".', stat, errmsg)
      return
    end if

    nx = int(size(slab, 1), ip)
    ny = int(size(slab, 2), ip)
    if (nx <= 0_ip .or. ny <= 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        '2-D slab dimensions must be positive.', stat, errmsg)
      return
    end if

    call normalize_hdate(hdate, norm_date, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    call lookup_field2d_defaults(field, found, def_xlvl, def_units, def_desc)
    if (.not. found .and. .not. present(xlvl)) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Unknown 2-D field "' // trim(field) // '" requires explicit xlvl.', stat, errmsg)
      return
    end if

    allocate(self%slab(nx, ny))
    self%slab = slab

    self%version = VERSION
    self%nx      = nx
    self%ny      = ny
    self%field   = trim(field)
    self%hdate   = norm_date

    if (present(xfcst)) then
      self%xfcst = xfcst
    else
      self%xfcst = 0.0_wp
    end if

    if (present(map_source)) then
      self%map_source = map_source
    else
      self%map_source = 'WPSIM_IO'
    end if

    if (found) then
      self%xlvl  = def_xlvl
      self%units = def_units
      self%desc  = def_desc
    else
      self%xlvl  = XLVL_SURFACE
      self%units = ''
      self%desc  = ''
    end if

    if (present(xlvl))  self%xlvl  = xlvl
    if (present(units)) self%units = units
    if (present(desc))  self%desc  = desc
  end subroutine init_field2d

  function wpsim_field2d_constructor(field, hdate, slab, xlvl, units, map_source, desc, xfcst) result(self)
    character(len=*), intent(in)           :: field
    character(len=*), intent(in)           :: hdate
    real(wp),         intent(in)           :: slab(:, :)
    real(wp),         intent(in), optional :: xlvl
    character(len=*), intent(in), optional :: units
    character(len=*), intent(in), optional :: map_source
    character(len=*), intent(in), optional :: desc
    real(wp),         intent(in), optional :: xfcst

    type(wpsim_field2d) :: self

    call self%init(field=field, hdate=hdate, slab=slab, xlvl=xlvl, units=units, &
                   map_source=map_source, desc=desc, xfcst=xfcst)
  end function wpsim_field2d_constructor

  subroutine init_field3d(self, field, hdate, slab, levels, units, map_source, desc, xfcst, stat, errmsg)
    class(wpsim_field3d), intent(out)          :: self
    character(len=*),     intent(in)           :: field
    character(len=*),     intent(in)           :: hdate
    real(wp),             intent(in)           :: slab(:, :, :)
    real(wp),             intent(in), optional :: levels(:)
    character(len=*),     intent(in), optional :: units
    character(len=*),     intent(in), optional :: map_source
    character(len=*),     intent(in), optional :: desc
    real(wp),             intent(in), optional :: xfcst
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip)        :: nx, ny, nz, i, lstat
    logical            :: found
    character(len=25)  :: def_units
    character(len=46)  :: def_desc
    character(len=24)  :: norm_date
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (len_trim(field) == 0 .or. len_trim(field) > 9) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Field name must be non-empty and at most 9 characters: "' // trim(field) // '".', stat, errmsg)
      return
    end if

    nx = int(size(slab, 1), ip)
    ny = int(size(slab, 2), ip)
    nz = int(size(slab, 3), ip)
    if (nx <= 0_ip .or. ny <= 0_ip .or. nz <= 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        '3-D slab dimensions must be positive.', stat, errmsg)
      return
    end if

    if (present(levels)) then
      if (size(levels) /= nz) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Size of levels(:) must match size(slab, 3).', stat, errmsg)
        return
      end if
    end if

    call normalize_hdate(hdate, norm_date, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    allocate(self%slab(nx, ny, nz))
    self%slab = slab

    allocate(self%levels(nz))
    if (present(levels)) then
      self%levels = levels
    else
      do i = 1_ip, nz
        self%levels(i) = real(i, wp)
      end do
    end if

    self%version = VERSION
    self%nx      = nx
    self%ny      = ny
    self%nz      = nz
    self%field   = trim(field)
    self%hdate   = norm_date

    if (present(xfcst)) then
      self%xfcst = xfcst
    else
      self%xfcst = 0.0_wp
    end if

    if (present(map_source)) then
      self%map_source = map_source
    else
      self%map_source = 'WPSIM_IO'
    end if

    call lookup_field3d_defaults(field, found, def_units, def_desc)
    if (found) then
      self%units = def_units
      self%desc  = def_desc
    else
      self%units = ''
      self%desc  = ''
    end if

    if (present(units)) self%units = units
    if (present(desc))  self%desc  = desc
  end subroutine init_field3d

  function wpsim_field3d_constructor(field, hdate, slab, levels, units, map_source, desc, xfcst) result(self)
    character(len=*), intent(in)           :: field
    character(len=*), intent(in)           :: hdate
    real(wp),         intent(in)           :: slab(:, :, :)
    real(wp),         intent(in), optional :: levels(:)
    character(len=*), intent(in), optional :: units
    character(len=*), intent(in), optional :: map_source
    character(len=*), intent(in), optional :: desc
    real(wp),         intent(in), optional :: xfcst

    type(wpsim_field3d) :: self

    call self%init(field=field, hdate=hdate, slab=slab, levels=levels, units=units, &
                   map_source=map_source, desc=desc, xfcst=xfcst)
  end function wpsim_field3d_constructor

  subroutine init_field3d_soil(self, field, hdate, slab, layers, units, map_source, desc, xfcst, stat, errmsg)
    class(wpsim_field3d_soil), intent(out)          :: self
    character(len=*),          intent(in)           :: field
    character(len=*),          intent(in)           :: hdate
    real(wp),                  intent(in)           :: slab(:, :, :)
    character(len=*),          intent(in)           :: layers(:)
    character(len=*),          intent(in), optional :: units
    character(len=*),          intent(in), optional :: map_source
    character(len=*),          intent(in), optional :: desc
    real(wp),                  intent(in), optional :: xfcst
    integer(ip),               intent(out), optional :: stat
    character(len=*),          intent(out), optional :: errmsg

    integer(ip)        :: nx, ny, nz, i, lstat
    integer            :: combined_len
    logical            :: found
    character(len=25)  :: def_units
    character(len=46)  :: def_desc
    character(len=24)  :: norm_date
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (len_trim(field) == 0 .or. len_trim(field) > 9) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Soil field base name must be non-empty and at most 9 characters.', stat, errmsg)
      return
    end if

    nx = int(size(slab, 1), ip)
    ny = int(size(slab, 2), ip)
    nz = int(size(slab, 3), ip)
    if (nx <= 0_ip .or. ny <= 0_ip .or. nz <= 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        '3-D soil slab dimensions must be positive.', stat, errmsg)
      return
    end if

    if (size(layers) /= nz) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Size of layers(:) must match size(slab, 3).', stat, errmsg)
      return
    end if

    do i = 1_ip, nz
      combined_len = len_trim(field) + len_trim(layers(i))
      if (len_trim(layers(i)) == 0 .or. combined_len > 9) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Soil field + layer name must be non-empty and at most 9 characters: "' // &
          trim(field) // trim(layers(i)) // '".', stat, errmsg)
        return
      end if
    end do

    call normalize_hdate(hdate, norm_date, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    allocate(self%slab(nx, ny, nz))
    allocate(self%name(nz))
    self%slab = slab

    self%version = VERSION
    self%nx      = nx
    self%ny      = ny
    self%nz      = nz
    self%field   = trim(field)
    self%hdate   = norm_date
    self%xlvl    = XLVL_SURFACE

    do i = 1_ip, nz
      self%name(i) = trim(field) // trim(layers(i))
    end do

    if (present(xfcst)) then
      self%xfcst = xfcst
    else
      self%xfcst = 0.0_wp
    end if

    if (present(map_source)) then
      self%map_source = map_source
    else
      self%map_source = 'WPSIM_IO'
    end if

    call lookup_soil_defaults(field, found, def_units, def_desc)
    if (found) then
      self%units = def_units
      self%desc  = def_desc
    else
      self%units = ''
      self%desc  = ''
    end if

    if (present(units)) self%units = units
    if (present(desc))  self%desc  = desc
  end subroutine init_field3d_soil

  function wpsim_field3d_soil_constructor(field, hdate, slab, layers, units, map_source, desc, xfcst) result(self)
    character(len=*), intent(in)           :: field
    character(len=*), intent(in)           :: hdate
    real(wp),         intent(in)           :: slab(:, :, :)
    character(len=*), intent(in)           :: layers(:)
    character(len=*), intent(in), optional :: units
    character(len=*), intent(in), optional :: map_source
    character(len=*), intent(in), optional :: desc
    real(wp),         intent(in), optional :: xfcst

    type(wpsim_field3d_soil) :: self

    call self%init(field=field, hdate=hdate, slab=slab, layers=layers, units=units, &
                   map_source=map_source, desc=desc, xfcst=xfcst)
  end function wpsim_field3d_soil_constructor

  function field3d_to_field2d(self) result(res)
    class(wpsim_field3d), intent(in) :: self
    type(wpsim_field2d), allocatable :: res(:)
    integer(ip)                      :: i

    allocate(res(self%nz))
    do i = 1_ip, self%nz
      call res(i)%init(field=trim(self%field), hdate=trim(self%hdate),     &
                       slab=self%slab(:, :, i), xlvl=self%levels(i),       &
                       units=trim(self%units),                             &
                       map_source=trim(self%map_source),                   &
                       desc=trim(self%desc), xfcst=self%xfcst)
    end do
  end function field3d_to_field2d

  function field3d_soil_to_field2d(self) result(res)
    class(wpsim_field3d_soil), intent(in) :: self
    type(wpsim_field2d), allocatable      :: res(:)
    integer(ip)                           :: i

    allocate(res(self%nz))
    do i = 1_ip, self%nz
      call res(i)%init(field=trim(self%name(i)), hdate=trim(self%hdate),   &
                       slab=self%slab(:, :, i), xlvl=self%xlvl,            &
                       units=trim(self%units),                             &
                       map_source=trim(self%map_source),                   &
                       desc=trim(self%desc), xfcst=self%xfcst)
    end do
  end function field3d_soil_to_field2d

  !---------------------------------------------------------------------
  ! Read-only getters on wpsim_field / wpsim_field2d / wpsim_field3d
  !---------------------------------------------------------------------

  pure function field_get_version(self) result(val)
    class(wpsim_field), intent(in) :: self
    integer(ip)                    :: val
    val = self%version
  end function field_get_version

  pure function field_get_nx(self) result(val)
    class(wpsim_field), intent(in) :: self
    integer(ip)                    :: val
    val = self%nx
  end function field_get_nx

  pure function field_get_ny(self) result(val)
    class(wpsim_field), intent(in) :: self
    integer(ip)                    :: val
    val = self%ny
  end function field_get_ny

  pure function field_get_xfcst(self) result(val)
    class(wpsim_field), intent(in) :: self
    real(wp)                       :: val
    val = self%xfcst
  end function field_get_xfcst

  pure function field_get_name(self) result(val)
    class(wpsim_field), intent(in) :: self
    character(len=:), allocatable  :: val
    val = trim(self%field)
  end function field_get_name

  pure function field_get_hdate(self) result(val)
    class(wpsim_field), intent(in) :: self
    character(len=:), allocatable  :: val
    val = trim(self%hdate)
  end function field_get_hdate

  pure function field_get_units(self) result(val)
    class(wpsim_field), intent(in) :: self
    character(len=:), allocatable  :: val
    val = trim(self%units)
  end function field_get_units

  pure function field_get_map_source(self) result(val)
    class(wpsim_field), intent(in) :: self
    character(len=:), allocatable  :: val
    val = trim(self%map_source)
  end function field_get_map_source

  pure function field_get_desc(self) result(val)
    class(wpsim_field), intent(in) :: self
    character(len=:), allocatable  :: val
    val = trim(self%desc)
  end function field_get_desc

  pure function field2d_get_xlvl(self) result(val)
    class(wpsim_field2d), intent(in) :: self
    real(wp)                         :: val
    val = self%xlvl
  end function field2d_get_xlvl

  pure function field2d_has_slab(self) result(val)
    class(wpsim_field2d), intent(in) :: self
    logical                          :: val
    val = allocated(self%slab)
  end function field2d_has_slab

  subroutine field2d_get_slab(self, slab, stat, errmsg)
    class(wpsim_field2d),  intent(in)            :: self
    real(wp), allocatable, intent(out)           :: slab(:, :)
    integer(ip),           intent(out), optional :: stat
    character(len=*),      intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. allocated(self%slab)) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Slab data is not loaded in this field.', stat, errmsg)
      return
    end if
    allocate(slab(size(self%slab, 1), size(self%slab, 2)))
    slab = self%slab
  end subroutine field2d_get_slab

  function field2d_slab_view(self) result(ptr)
    class(wpsim_field2d), intent(in), target :: self
    real(wp), pointer                        :: ptr(:, :)

    if (allocated(self%slab)) then
      ptr => self%slab
    else
      ptr => null()
    end if
  end function field2d_slab_view

  pure function field3d_get_nz(self) result(val)
    class(wpsim_field3d), intent(in) :: self
    integer(ip)                      :: val
    val = self%nz
  end function field3d_get_nz

  pure function field3d_soil_get_nz(self) result(val)
    class(wpsim_field3d_soil), intent(in) :: self
    integer(ip)                           :: val
    val = self%nz
  end function field3d_soil_get_nz

  !---------------------------------------------------------------------
  ! wpsim_record methods
  !---------------------------------------------------------------------

  subroutine init_record(self, proj, field, stat, errmsg)
    class(wpsim_record), intent(out)           :: self
    type(wpsim_proj),    intent(in)            :: proj
    type(wpsim_field2d), intent(in)            :: field
    integer(ip),         intent(out), optional :: stat
    character(len=*),    intent(out), optional :: errmsg

    integer(ip)        :: lstat
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    call proj%validate(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (.not. allocated(field%slab)) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Cannot initialize wpsim_record with an unallocated field2d slab.', stat, errmsg)
      return
    end if

    self%proj  = proj
    self%field = field
  end subroutine init_record

  subroutine read_record(self, iunit, eof, stat, errmsg, read_slab)
    class(wpsim_record), intent(out)           :: self
    integer,             intent(in)            :: iunit
    logical,             intent(out), optional :: eof
    integer(ip),         intent(out), optional :: stat
    character(len=*),    intent(out), optional :: errmsg
    logical,             intent(in),  optional :: read_slab

    integer(i64)       :: rec_bytes, expected_proj_bytes, expected_slab_bytes
    integer(ip)        :: lstat
    logical            :: local_eof, load_slab
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (present(eof)) eof = .false.
    load_slab = .true.
    if (present(read_slab)) load_slab = read_slab

    ! --- Record 1: format version (4 bytes) ---
    call stream_read_rec_begin(iunit, 4_i64, rec_bytes, allow_eof=.true., &
                               eof=local_eof, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if
    if (local_eof) then
      if (present(eof)) then
        eof = .true.
      else
        call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
      end if
      return
    end if

    call stream_read_int32(iunit, self%field%version, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if
    call stream_read_rec_end(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (self%field%version /= VERSION) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, &
        'Unsupported WPS intermediate format version (only version 5 is supported).', stat, errmsg)
      return
    end if

    ! --- Record 2: field metadata (156 bytes) ---
    call stream_read_rec_begin(iunit, 156_i64, rec_bytes, allow_eof=.false., stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading metadata record header: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    call stream_read_chars(iunit, self%field%hdate, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%field%xfcst, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_chars(iunit, self%field%map_source, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_chars(iunit, self%field%field, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_chars(iunit, self%field%units, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_chars(iunit, self%field%desc, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%field%xlvl, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_int32(iunit, self%field%nx, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_int32(iunit, self%field%ny, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_int32(iunit, self%proj%iproj, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_rec_end(iunit, 156_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading field metadata: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    if (self%field%nx <= 0_ip .or. self%field%ny <= 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, &
        'Invalid grid dimensions (nx/ny <= 0) in WPS intermediate record.', stat, errmsg)
      return
    end if

    ! --- Record 3: map projection ---
    select case (self%proj%iproj)
    case (IPROJ_LATLON)
      expected_proj_bytes = 28_i64
    case (IPROJ_MERCATOR)
      expected_proj_bytes = 32_i64
    case (IPROJ_LAMBERT_CONFORMAL)
      expected_proj_bytes = 40_i64
    case (IPROJ_GAUSSIAN)
      expected_proj_bytes = 28_i64
    case (IPROJ_POLAR_STEREOGRAPHIC)
      expected_proj_bytes = 36_i64
    case default
      call wpsim_handle_error(WPSIM_ERR_FORMAT, &
        'Unsupported map projection code in WPS intermediate file.', stat, errmsg)
      return
    end select

    call stream_read_rec_begin(iunit, expected_proj_bytes, rec_bytes, allow_eof=.false., &
                               stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading projection record header: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    call stream_read_chars(iunit, self%proj%startloc, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%startlat, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%startlon, stat=lstat, errmsg=lerrmsg)

    if (lstat == WPSIM_OK) then
      select case (self%proj%iproj)
      case (IPROJ_LATLON)
        call stream_read_real32(iunit, self%proj%deltalat, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%deltalon, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_MERCATOR)
        call stream_read_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_LAMBERT_CONFORMAL)
        call stream_read_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%xlonc, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%truelat2, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_GAUSSIAN)
        call stream_read_real32(iunit, self%proj%nlats, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%deltalon, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_POLAR_STEREOGRAPHIC)
        call stream_read_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%xlonc, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_read_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      end select
    end if

    if (lstat == WPSIM_OK) call stream_read_rec_end(iunit, expected_proj_bytes, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading projection record: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 4: wind rotation flag (4 bytes) ---
    call stream_read_rec_begin(iunit, 4_i64, rec_bytes, allow_eof=.false., stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_logical(iunit, self%proj%is_wind_grid_rel, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_read_rec_end(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading wind rotation flag: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 5: 2-D slab data (nx * ny * 4 bytes) ---
    expected_slab_bytes = int(self%field%nx, i64) * int(self%field%ny, i64) * 4_i64
    call stream_read_rec_begin(iunit, expected_slab_bytes, rec_bytes, allow_eof=.false., &
                               stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed reading slab record header: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    if (load_slab) then
      allocate(self%field%slab(self%field%nx, self%field%ny))
      call stream_read_slab(iunit, self%field%slab, stat=lstat, errmsg=lerrmsg)
      if (lstat == WPSIM_OK) call stream_read_rec_end(iunit, expected_slab_bytes, stat=lstat, errmsg=lerrmsg)
    else
      call stream_skip_slab_and_end(iunit, expected_slab_bytes, stat=lstat, errmsg=lerrmsg)
    end if

    if (lstat /= WPSIM_OK) then
      if (allocated(self%field%slab)) deallocate(self%field%slab)
      call wpsim_handle_error(lstat, 'Failed reading slab data: ' // trim(lerrmsg), stat, errmsg)
      return
    end if
  end subroutine read_record

  subroutine write_record(self, iunit, stat, errmsg)
    class(wpsim_record), intent(in)            :: self
    integer,             intent(in)            :: iunit
    integer(ip),         intent(out), optional :: stat
    character(len=*),    intent(out), optional :: errmsg

    integer(i64)       :: proj_bytes, slab_bytes
    integer(ip)        :: lstat
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    call self%proj%validate(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (.not. allocated(self%field%slab)) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot write record with unallocated slab data.', stat, errmsg)
      return
    end if

    if (self%field%nx <= 0_ip .or. self%field%ny <= 0_ip .or. &
        size(self%field%slab, 1) /= self%field%nx .or.        &
        size(self%field%slab, 2) /= self%field%ny) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Record nx/ny metadata does not match allocated slab dimensions.', stat, errmsg)
      return
    end if

    ! --- Record 1: version (4 bytes) ---
    call stream_write_rec_begin(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_int32(iunit, self%field%version, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_rec_end(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed writing format version: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 2: field metadata (156 bytes) ---
    call stream_write_rec_begin(iunit, 156_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%field%hdate, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%field%xfcst, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%field%map_source, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%field%field, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%field%units, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%field%desc, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%field%xlvl, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_int32(iunit, self%field%nx, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_int32(iunit, self%field%ny, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_int32(iunit, self%proj%iproj, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_rec_end(iunit, 156_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed writing field metadata: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 3: map projection ---
    select case (self%proj%iproj)
    case (IPROJ_LATLON)
      proj_bytes = 28_i64
    case (IPROJ_MERCATOR)
      proj_bytes = 32_i64
    case (IPROJ_LAMBERT_CONFORMAL)
      proj_bytes = 40_i64
    case (IPROJ_GAUSSIAN)
      proj_bytes = 28_i64
    case (IPROJ_POLAR_STEREOGRAPHIC)
      proj_bytes = 36_i64
    case default
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, 'Unsupported map projection code.', stat, errmsg)
      return
    end select

    call stream_write_rec_begin(iunit, proj_bytes, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_chars(iunit, self%proj%startloc, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%startlat, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%startlon, stat=lstat, errmsg=lerrmsg)

    if (lstat == WPSIM_OK) then
      select case (self%proj%iproj)
      case (IPROJ_LATLON)
        call stream_write_real32(iunit, self%proj%deltalat, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%deltalon, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_MERCATOR)
        call stream_write_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_LAMBERT_CONFORMAL)
        call stream_write_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%xlonc, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%truelat2, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_GAUSSIAN)
        call stream_write_real32(iunit, self%proj%nlats, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%deltalon, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      case (IPROJ_POLAR_STEREOGRAPHIC)
        call stream_write_real32(iunit, self%proj%dx, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%dy, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%xlonc, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%truelat1, stat=lstat, errmsg=lerrmsg)
        if (lstat == WPSIM_OK) call stream_write_real32(iunit, self%proj%earth_radius, stat=lstat, errmsg=lerrmsg)
      end select
    end if

    if (lstat == WPSIM_OK) call stream_write_rec_end(iunit, proj_bytes, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed writing projection record: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 4: wind rotation flag (4 bytes) ---
    call stream_write_rec_begin(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_logical(iunit, self%proj%is_wind_grid_rel, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_rec_end(iunit, 4_i64, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed writing wind rotation flag: ' // trim(lerrmsg), stat, errmsg)
      return
    end if

    ! --- Record 5: 2-D slab data ---
    slab_bytes = int(self%field%nx, i64) * int(self%field%ny, i64) * 4_i64
    call stream_write_rec_begin(iunit, slab_bytes, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_slab(iunit, self%field%slab, stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call stream_write_rec_end(iunit, slab_bytes, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed writing slab data: ' // trim(lerrmsg), stat, errmsg)
      return
    end if
  end subroutine write_record

  subroutine print_record(self, unit, stat, errmsg)
    class(wpsim_record), intent(in)            :: self
    integer,             intent(in),  optional :: unit
    integer(ip),         intent(out), optional :: stat
    character(len=*),    intent(out), optional :: errmsg

    integer  :: out_unit, ios
    real(wp) :: ref_x, ref_y

    call wpsim_set_ok(stat, errmsg)
    out_unit = output_unit
    if (present(unit)) out_unit = unit

    if (trim(self%proj%startloc) == trim(CENTER)) then
      ref_x = real(self%field%nx + 1_ip, wp) * 0.5_wp
      ref_y = real(self%field%ny + 1_ip, wp) * 0.5_wp
    else
      ref_x = 1.0_wp
      ref_y = 1.0_wp
    end if

    write(out_unit, '(a)', iostat=ios) '================================================'
    if (ios == 0) write(out_unit, '(a, a)', iostat=ios) ' FIELD = ', trim(self%field%field)
    if (ios == 0) write(out_unit, '(a, a, a, a)', iostat=ios) &
      ' UNITS = ', trim(self%field%units), ' DESCRIPTION = ', trim(self%field%desc)
    if (ios == 0) write(out_unit, '(a, a, a, f12.4)', iostat=ios) &
      ' DATE = ', trim(self%field%hdate), ' FCST = ', self%field%xfcst
    if (ios == 0) write(out_unit, '(a, a)', iostat=ios) ' SOURCE = ', trim(self%field%map_source)
    if (ios == 0) write(out_unit, '(a, f12.2)', iostat=ios) ' LEVEL = ', self%field%xlvl
    if (ios == 0) write(out_unit, '(a, i0, 1x, i0)', iostat=ios) ' I,J DIMS = ', self%field%nx, self%field%ny

    if (ios == 0) then
      select case (self%proj%iproj)
      case (IPROJ_LATLON)
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = LAT LON'
        if (ios == 0) write(out_unit, '(a, a)', iostat=ios) '   STARTLOC = ', trim(self%proj%startloc)
        if (ios == 0) write(out_unit, '(a, f10.3, 1x, f10.3)', iostat=ios) '   REF_X, REF_Y = ', ref_x, ref_y
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   REF_LAT, REF_LON = ', self%proj%startlat, self%proj%startlon
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   DLAT, DLON = ', self%proj%deltalat, self%proj%deltalon
      case (IPROJ_MERCATOR)
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = MERCATOR'
        if (ios == 0) write(out_unit, '(a, a)', iostat=ios) '   STARTLOC = ', trim(self%proj%startloc)
        if (ios == 0) write(out_unit, '(a, f10.3, 1x, f10.3)', iostat=ios) '   REF_X, REF_Y = ', ref_x, ref_y
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   REF_LAT, REF_LON = ', self%proj%startlat, self%proj%startlon
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) '   DX, DY = ', self%proj%dx, self%proj%dy
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   TRUELAT1 = ', self%proj%truelat1
      case (IPROJ_LAMBERT_CONFORMAL)
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = LAMBERT'
        if (ios == 0) write(out_unit, '(a, a)', iostat=ios) '   STARTLOC = ', trim(self%proj%startloc)
        if (ios == 0) write(out_unit, '(a, f10.3, 1x, f10.3)', iostat=ios) '   REF_X, REF_Y = ', ref_x, ref_y
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   REF_LAT, REF_LON = ', self%proj%startlat, self%proj%startlon
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) '   DX, DY = ', self%proj%dx, self%proj%dy
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   XLONC = ', self%proj%xlonc
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   TRUELAT1 = ', self%proj%truelat1
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   TRUELAT2 = ', self%proj%truelat2
      case (IPROJ_GAUSSIAN)
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = GAUSSIAN'
        if (ios == 0) write(out_unit, '(a, a)', iostat=ios) '   STARTLOC = ', trim(self%proj%startloc)
        if (ios == 0) write(out_unit, '(a, f10.3, 1x, f10.3)', iostat=ios) '   REF_X, REF_Y = ', ref_x, ref_y
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   REF_LAT, REF_LON = ', self%proj%startlat, self%proj%startlon
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   NLATS = ', self%proj%nlats
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   DLON = ', self%proj%deltalon
      case (IPROJ_POLAR_STEREOGRAPHIC)
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = POLAR STEREOGRAPHIC'
        if (ios == 0) write(out_unit, '(a, a)', iostat=ios) '   STARTLOC = ', trim(self%proj%startloc)
        if (ios == 0) write(out_unit, '(a, f10.3, 1x, f10.3)', iostat=ios) '   REF_X, REF_Y = ', ref_x, ref_y
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) &
          '   REF_LAT, REF_LON = ', self%proj%startlat, self%proj%startlon
        if (ios == 0) write(out_unit, '(a, f12.5, 1x, f12.5)', iostat=ios) '   DX, DY = ', self%proj%dx, self%proj%dy
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   XLONC = ', self%proj%xlonc
        if (ios == 0) write(out_unit, '(a, f12.5)', iostat=ios) '   TRUELAT1 = ', self%proj%truelat1
      case default
        write(out_unit, '(a, i0, a)', iostat=ios) ' IPROJ = ', self%proj%iproj, ' PROJECTION = UNKNOWN'
      end select
    end if

    if (ios == 0) write(out_unit, '(a, f12.4)', iostat=ios) '   EARTH_RADIUS = ', self%proj%earth_radius
    if (ios == 0) write(out_unit, '(a, l1)', iostat=ios) '   IS_WIND_GRID_REL = ', self%proj%is_wind_grid_rel
    if (ios == 0) then
      if (allocated(self%field%slab)) then
        if (size(self%field%slab, 1) > 0 .and. size(self%field%slab, 2) > 0) then
          write(out_unit, '(a, g0)', iostat=ios) ' DATA(1,1) = ', self%field%slab(1, 1)
        else
          write(out_unit, '(a)', iostat=ios) ' DATA(1,1) = <empty>'
        end if
      else
        write(out_unit, '(a)', iostat=ios) ' DATA(1,1) = <not loaded>'
      end if
    end if

    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while printing wpsim_record.', stat, errmsg)
    end if
  end subroutine print_record

  pure function record_get_proj(self) result(proj)
    class(wpsim_record), intent(in) :: self
    type(wpsim_proj)                :: proj
    proj = self%proj
  end function record_get_proj

  pure function record_get_field(self) result(field)
    class(wpsim_record), intent(in) :: self
    type(wpsim_field2d)             :: field
    field = self%field
  end function record_get_field

  pure function record_get_version(self) result(val)
    class(wpsim_record), intent(in) :: self
    integer(ip)                     :: val
    val = self%field%get_version()
  end function record_get_version

  pure function record_get_nx(self) result(val)
    class(wpsim_record), intent(in) :: self
    integer(ip)                     :: val
    val = self%field%get_nx()
  end function record_get_nx

  pure function record_get_ny(self) result(val)
    class(wpsim_record), intent(in) :: self
    integer(ip)                     :: val
    val = self%field%get_ny()
  end function record_get_ny

  pure function record_get_xlvl(self) result(val)
    class(wpsim_record), intent(in) :: self
    real(wp)                        :: val
    val = self%field%get_xlvl()
  end function record_get_xlvl

  pure function record_get_xfcst(self) result(val)
    class(wpsim_record), intent(in) :: self
    real(wp)                        :: val
    val = self%field%get_xfcst()
  end function record_get_xfcst

  pure function record_get_name(self) result(val)
    class(wpsim_record), intent(in) :: self
    character(len=:), allocatable   :: val
    val = self%field%get_name()
  end function record_get_name

  pure function record_get_hdate(self) result(val)
    class(wpsim_record), intent(in) :: self
    character(len=:), allocatable   :: val
    val = self%field%get_hdate()
  end function record_get_hdate

  pure function record_get_units(self) result(val)
    class(wpsim_record), intent(in) :: self
    character(len=:), allocatable   :: val
    val = self%field%get_units()
  end function record_get_units

  pure function record_get_map_source(self) result(val)
    class(wpsim_record), intent(in) :: self
    character(len=:), allocatable   :: val
    val = self%field%get_map_source()
  end function record_get_map_source

  pure function record_get_desc(self) result(val)
    class(wpsim_record), intent(in) :: self
    character(len=:), allocatable   :: val
    val = self%field%get_desc()
  end function record_get_desc

  pure function record_has_slab(self) result(val)
    class(wpsim_record), intent(in) :: self
    logical                         :: val
    val = self%field%has_slab()
  end function record_has_slab

  subroutine record_get_slab(self, slab, stat, errmsg)
    class(wpsim_record),   intent(in)            :: self
    real(wp), allocatable, intent(out)           :: slab(:, :)
    integer(ip),           intent(out), optional :: stat
    character(len=*),      intent(out), optional :: errmsg

    call self%field%get_slab(slab, stat=stat, errmsg=errmsg)
  end subroutine record_get_slab

  function record_slab_view(self) result(ptr)
    class(wpsim_record), intent(in), target :: self
    real(wp), pointer                       :: ptr(:, :)

    ptr => self%field%slab_view()
  end function record_slab_view

end module wpsim_fields
