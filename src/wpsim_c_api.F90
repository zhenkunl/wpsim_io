module wpsim_c_api
!-----------------------------------------------------------------------
! C ABI wrapper (iso_c_binding) over wpsim_io for C/C++ and Python ctypes.
! All functions return int32 status codes (WPSIM_OK / WPSIM_EOF / ERR_*)
! and never call error stop.
!-----------------------------------------------------------------------
  use iso_c_binding,    only: c_ptr, c_null_ptr, c_associated, c_loc,           &
                              c_f_pointer, c_int32_t, c_int64_t, c_float,       &
                              c_char, c_null_char
  use wpsim_constants,  only: ip, i64, wp, MAX_FILENAME_LEN,                    &
                              WPSIM_OK, WPSIM_EOF, WPSIM_ERR_INVALID_ARG,       &
                              WPSIM_ERR_STATE
  use wpsim_projection, only: wpsim_proj
  use wpsim_fields,     only: wpsim_field2d, wpsim_field3d, wpsim_field3d_soil, &
                              wpsim_record
  use wpsim_files,      only: wpsim_file
  use wpsim_dataset_mod, only: wpsim_dataset, wpsim_index_entry
  use wpsim_interp_mod,  only: wpsim_interpolate
  implicit none
  private

  type, bind(C), public :: wpsim_proj_c
    integer(c_int32_t) :: iproj
    real(c_float)      :: nlats
    real(c_float)      :: startlat
    real(c_float)      :: startlon
    real(c_float)      :: deltalat
    real(c_float)      :: deltalon
    real(c_float)      :: dx
    real(c_float)      :: dy
    real(c_float)      :: xlonc
    real(c_float)      :: truelat1
    real(c_float)      :: truelat2
    real(c_float)      :: earth_radius
    integer(c_int32_t) :: is_wind_grid_rel
    character(kind=c_char) :: startloc(9)
  end type wpsim_proj_c

  type, bind(C), public :: wpsim_record_meta_c
    integer(c_int32_t)     :: version
    integer(c_int32_t)     :: nx
    integer(c_int32_t)     :: ny
    real(c_float)          :: xlvl
    real(c_float)          :: xfcst
    character(kind=c_char) :: field(10)
    character(kind=c_char) :: hdate(25)
    character(kind=c_char) :: units(26)
    character(kind=c_char) :: map_source(33)
    character(kind=c_char) :: desc(47)
    integer(c_int32_t)     :: has_slab
    type(wpsim_proj_c)     :: proj
  end type wpsim_record_meta_c

  type, bind(C), public :: wpsim_index_entry_c
    integer(c_int32_t)     :: file_idx
    integer(c_int64_t)     :: byte_offset
    integer(c_int32_t)     :: nx
    integer(c_int32_t)     :: ny
    integer(c_int32_t)     :: iproj
    real(c_float)          :: xlvl
    real(c_float)          :: xfcst
    character(kind=c_char) :: hdate(25)
    character(kind=c_char) :: field(10)
    character(kind=c_char) :: units(26)
    character(kind=c_char) :: map_source(33)
    character(kind=c_char) :: desc(47)
  end type wpsim_index_entry_c

  public :: wpsim_record_create, wpsim_record_destroy,                          &
            wpsim_record_get_meta, wpsim_record_get_slab_copy,                  &
            wpsim_record_slab_ptr
  public :: wpsim_file_create, wpsim_file_destroy, wpsim_file_open,             &
            wpsim_file_close, wpsim_file_rewind, wpsim_file_tell,               &
            wpsim_file_read_next, wpsim_file_read_at, wpsim_file_read_all,      &
            wpsim_file_num_records, wpsim_file_get_record,                      &
            wpsim_file_write_2d, wpsim_file_write_3d, wpsim_file_write_soil
  public :: wpsim_dataset_create, wpsim_dataset_destroy,                        &
            wpsim_dataset_open_files, wpsim_dataset_open_write,                 &
            wpsim_dataset_close, wpsim_dataset_index,                           &
            wpsim_dataset_num_records, wpsim_dataset_get_index_entry,           &
            wpsim_dataset_get_record, wpsim_dataset_read_next,                  &
            wpsim_dataset_rewind, wpsim_dataset_write_2d,                       &
            wpsim_dataset_write_3d, wpsim_dataset_write_soil,                   &
            wpsim_dataset_num_written_files, wpsim_dataset_get_written_file
  public :: wpsim_interpolate_single_c, wpsim_interpolate_multi_c

contains

  !---------------------------------------------------------------------
  ! Internal C <-> Fortran conversion helpers
  !---------------------------------------------------------------------

  function c_ptr_to_f_string(cstr) result(fstr)
    type(c_ptr), intent(in)       :: cstr
    character(len=:), allocatable :: fstr
    character(kind=c_char), pointer :: carr(:)
    integer :: n, i

    if (.not. c_associated(cstr)) then
      fstr = ''
      return
    end if
    call c_f_pointer(cstr, carr, [MAX_FILENAME_LEN + 1])
    n = 0
    do i = 1, MAX_FILENAME_LEN + 1
      if (carr(i) == c_null_char) exit
      n = i
    end do
    allocate(character(len=n) :: fstr)
    do i = 1, n
      fstr(i:i) = carr(i)
    end do
  end function c_ptr_to_f_string

  pure subroutine f_string_to_c_array(fstr, carr)
    character(len=*),       intent(in)  :: fstr
    character(kind=c_char), intent(out) :: carr(:)
    integer :: i, n, cap

    cap = size(carr)
    if (cap <= 0) return
    n = min(len_trim(fstr), cap - 1)
    do i = 1, n
      carr(i) = fstr(i:i)
    end do
    carr(n + 1) = c_null_char
    if (n + 2 <= cap) carr(n + 2:cap) = c_null_char
  end subroutine f_string_to_c_array

  subroutine write_c_errmsg(errmsg_ptr, errmsg_len, msg)
    type(c_ptr),        intent(in) :: errmsg_ptr
    integer(c_int32_t), intent(in) :: errmsg_len
    character(len=*),   intent(in) :: msg
    character(kind=c_char), pointer :: buf(:)

    if (.not. c_associated(errmsg_ptr) .or. errmsg_len <= 0_c_int32_t) return
    call c_f_pointer(errmsg_ptr, buf, [int(errmsg_len)])
    call f_string_to_c_array(msg, buf)
  end subroutine write_c_errmsg

  pure function c_array_to_f_string(carr) result(fstr)
    character(kind=c_char), intent(in) :: carr(:)
    character(len=:), allocatable      :: fstr
    integer :: i, n

    n = 0
    do i = 1, size(carr)
      if (carr(i) == c_null_char) exit
      n = i
    end do
    allocate(character(len=n) :: fstr)
    do i = 1, n
      fstr(i:i) = carr(i)
    end do
  end function c_array_to_f_string

  pure subroutine proj_f_to_c(pf, pc)
    type(wpsim_proj),   intent(in)  :: pf
    type(wpsim_proj_c), intent(out) :: pc

    pc%iproj        = pf%iproj
    pc%nlats        = pf%nlats
    pc%startlat     = pf%startlat
    pc%startlon     = pf%startlon
    pc%deltalat     = pf%deltalat
    pc%deltalon     = pf%deltalon
    pc%dx           = pf%dx
    pc%dy           = pf%dy
    pc%xlonc        = pf%xlonc
    pc%truelat1     = pf%truelat1
    pc%truelat2     = pf%truelat2
    pc%earth_radius = pf%earth_radius
    if (pf%is_wind_grid_rel) then
      pc%is_wind_grid_rel = 1_c_int32_t
    else
      pc%is_wind_grid_rel = 0_c_int32_t
    end if
    call f_string_to_c_array(pf%startloc, pc%startloc)
  end subroutine proj_f_to_c

  subroutine proj_c_to_f(pc, pf, stat, errmsg)
    type(wpsim_proj_c), intent(in)  :: pc
    type(wpsim_proj),   intent(out) :: pf
    integer(ip),        intent(out) :: stat
    character(len=*),   intent(out) :: errmsg

    character(len=:), allocatable :: loc
    logical :: wind_rel

    loc      = c_array_to_f_string(pc%startloc)
    wind_rel = (pc%is_wind_grid_rel /= 0_c_int32_t)

    if (len_trim(loc) == 0) loc = 'SWCORNER'

    call pf%init(iproj=pc%iproj, startlat=pc%startlat, startlon=pc%startlon, &
                 nlats=pc%nlats, deltalat=pc%deltalat, deltalon=pc%deltalon, &
                 dx=pc%dx, dy=pc%dy, xlonc=pc%xlonc, truelat1=pc%truelat1,   &
                 truelat2=pc%truelat2, earth_rad=pc%earth_radius,            &
                 is_wind_grid_rel=wind_rel, startloc=loc,                    &
                 stat=stat, errmsg=errmsg)
  end subroutine proj_c_to_f

  subroutine build_field2d_from_c(field_c, hdate_c, nx, ny, slab_ptr, has_xlvl, xlvl, &
                                  units_c, map_source_c, desc_c, has_xfcst, xfcst,    &
                                  fld, stat, errmsg)
    type(c_ptr),        intent(in), value :: field_c, hdate_c, slab_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c
    integer(c_int32_t), intent(in), value :: nx, ny, has_xlvl, has_xfcst
    real(c_float),      intent(in), value :: xlvl, xfcst
    type(wpsim_field2d), intent(out)      :: fld
    integer(ip),         intent(out)      :: stat
    character(len=*),    intent(out)      :: errmsg

    real(wp), pointer             :: slab(:, :)
    character(len=:), allocatable :: fname, hdate, units, msrc, desc

    if (.not. c_associated(slab_ptr) .or. nx <= 0_c_int32_t .or. ny <= 0_c_int32_t) then
      stat   = WPSIM_ERR_INVALID_ARG
      errmsg = 'Invalid slab pointer or dimensions.'
      return
    end if
    call c_f_pointer(slab_ptr, slab, [int(nx), int(ny)])

    fname = c_ptr_to_f_string(field_c)
    hdate = c_ptr_to_f_string(hdate_c)
    units = c_ptr_to_f_string(units_c)
    msrc  = c_ptr_to_f_string(map_source_c)
    desc  = c_ptr_to_f_string(desc_c)

    if (has_xlvl /= 0_c_int32_t) then
      call fld%init(field=fname, hdate=hdate, slab=slab, xlvl=xlvl, stat=stat, errmsg=errmsg)
    else
      call fld%init(field=fname, hdate=hdate, slab=slab, stat=stat, errmsg=errmsg)
    end if
    if (stat /= WPSIM_OK) return

    ! Apply optional metadata overrides cleanly by re-initializing only when provided
    if (c_associated(units_c) .or. c_associated(map_source_c) .or. &
        c_associated(desc_c) .or. has_xfcst /= 0_c_int32_t) then
      if (.not. c_associated(units_c))      units = fld%get_units()
      if (.not. c_associated(map_source_c)) msrc  = fld%get_map_source()
      if (.not. c_associated(desc_c))       desc  = fld%get_desc()
      if (has_xfcst /= 0_c_int32_t) then
        call fld%init(field=fname, hdate=hdate, slab=slab, xlvl=fld%get_xlvl(), &
                      units=units, map_source=msrc, desc=desc, xfcst=xfcst,     &
                      stat=stat, errmsg=errmsg)
      else
        call fld%init(field=fname, hdate=hdate, slab=slab, xlvl=fld%get_xlvl(), &
                      units=units, map_source=msrc, desc=desc,                  &
                      stat=stat, errmsg=errmsg)
      end if
    end if
  end subroutine build_field2d_from_c

  subroutine build_field3d_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, has_levels, levels_ptr, &
                                  units_c, map_source_c, desc_c, has_xfcst, xfcst,                &
                                  fld, stat, errmsg)
    type(c_ptr),        intent(in), value :: field_c, hdate_c, slab_ptr, levels_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c
    integer(c_int32_t), intent(in), value :: nx, ny, nz, has_levels, has_xfcst
    real(c_float),      intent(in), value :: xfcst
    type(wpsim_field3d), intent(out)      :: fld
    integer(ip),         intent(out)      :: stat
    character(len=*),    intent(out)      :: errmsg

    real(wp), pointer             :: slab(:, :, :), levels(:)
    character(len=:), allocatable :: fname, hdate, units, msrc, desc

    if (.not. c_associated(slab_ptr) .or. nx <= 0_c_int32_t .or. &
        ny <= 0_c_int32_t .or. nz <= 0_c_int32_t) then
      stat   = WPSIM_ERR_INVALID_ARG
      errmsg = 'Invalid 3-D slab pointer or dimensions.'
      return
    end if
    call c_f_pointer(slab_ptr, slab, [int(nx), int(ny), int(nz)])

    fname = c_ptr_to_f_string(field_c)
    hdate = c_ptr_to_f_string(hdate_c)
    units = c_ptr_to_f_string(units_c)
    msrc  = c_ptr_to_f_string(map_source_c)
    desc  = c_ptr_to_f_string(desc_c)

    if (has_levels /= 0_c_int32_t .and. c_associated(levels_ptr)) then
      call c_f_pointer(levels_ptr, levels, [int(nz)])
      call fld%init(field=fname, hdate=hdate, slab=slab, levels=levels, stat=stat, errmsg=errmsg)
    else
      call fld%init(field=fname, hdate=hdate, slab=slab, stat=stat, errmsg=errmsg)
    end if
    if (stat /= WPSIM_OK) return

    if (c_associated(units_c) .or. c_associated(map_source_c) .or. &
        c_associated(desc_c) .or. has_xfcst /= 0_c_int32_t) then
      if (.not. c_associated(units_c))      units = fld%get_units()
      if (.not. c_associated(map_source_c)) msrc  = fld%get_map_source()
      if (.not. c_associated(desc_c))       desc  = fld%get_desc()
      if (has_levels /= 0_c_int32_t .and. c_associated(levels_ptr)) then
        call c_f_pointer(levels_ptr, levels, [int(nz)])
        if (has_xfcst /= 0_c_int32_t) then
          call fld%init(field=fname, hdate=hdate, slab=slab, levels=levels, &
                        units=units, map_source=msrc, desc=desc, xfcst=xfcst, stat=stat, errmsg=errmsg)
        else
          call fld%init(field=fname, hdate=hdate, slab=slab, levels=levels, &
                        units=units, map_source=msrc, desc=desc, stat=stat, errmsg=errmsg)
        end if
      else
        if (has_xfcst /= 0_c_int32_t) then
          call fld%init(field=fname, hdate=hdate, slab=slab, &
                        units=units, map_source=msrc, desc=desc, xfcst=xfcst, stat=stat, errmsg=errmsg)
        else
          call fld%init(field=fname, hdate=hdate, slab=slab, &
                        units=units, map_source=msrc, desc=desc, stat=stat, errmsg=errmsg)
        end if
      end if
    end if
  end subroutine build_field3d_from_c

  subroutine build_soil_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, layers_ptr, layer_stride, &
                               units_c, map_source_c, desc_c, has_xfcst, xfcst,                  &
                               fld, stat, errmsg)
    type(c_ptr),              intent(in), value :: field_c, hdate_c, slab_ptr, layers_ptr
    type(c_ptr),              intent(in), value :: units_c, map_source_c, desc_c
    integer(c_int32_t),       intent(in), value :: nx, ny, nz, layer_stride, has_xfcst
    real(c_float),            intent(in), value :: xfcst
    type(wpsim_field3d_soil), intent(out)       :: fld
    integer(ip),              intent(out)       :: stat
    character(len=*),         intent(out)       :: errmsg

    real(wp), pointer               :: slab(:, :, :)
    character(kind=c_char), pointer :: raw(:, :)
    character(len=16), allocatable  :: layers(:)
    character(len=:), allocatable   :: fname, hdate, units, msrc, desc
    integer :: k

    if (.not. c_associated(slab_ptr) .or. .not. c_associated(layers_ptr) .or. &
        nx <= 0_c_int32_t .or. ny <= 0_c_int32_t .or. nz <= 0_c_int32_t .or.  &
        layer_stride <= 0_c_int32_t) then
      stat   = WPSIM_ERR_INVALID_ARG
      errmsg = 'Invalid soil slab or layers arguments.'
      return
    end if

    call c_f_pointer(slab_ptr, slab, [int(nx), int(ny), int(nz)])
    call c_f_pointer(layers_ptr, raw, [int(layer_stride), int(nz)])
    allocate(layers(nz))
    do k = 1, int(nz)
      layers(k) = c_array_to_f_string(raw(:, k))
    end do

    fname = c_ptr_to_f_string(field_c)
    hdate = c_ptr_to_f_string(hdate_c)
    units = c_ptr_to_f_string(units_c)
    msrc  = c_ptr_to_f_string(map_source_c)
    desc  = c_ptr_to_f_string(desc_c)

    call fld%init(field=fname, hdate=hdate, slab=slab, layers=layers, stat=stat, errmsg=errmsg)
    if (stat /= WPSIM_OK) return

    if (c_associated(units_c) .or. c_associated(map_source_c) .or. &
        c_associated(desc_c) .or. has_xfcst /= 0_c_int32_t) then
      if (.not. c_associated(units_c))      units = fld%get_units()
      if (.not. c_associated(map_source_c)) msrc  = fld%get_map_source()
      if (.not. c_associated(desc_c))       desc  = fld%get_desc()
      if (has_xfcst /= 0_c_int32_t) then
        call fld%init(field=fname, hdate=hdate, slab=slab, layers=layers, &
                      units=units, map_source=msrc, desc=desc, xfcst=xfcst, stat=stat, errmsg=errmsg)
      else
        call fld%init(field=fname, hdate=hdate, slab=slab, layers=layers, &
                      units=units, map_source=msrc, desc=desc, stat=stat, errmsg=errmsg)
      end if
    end if
  end subroutine build_soil_from_c

  !---------------------------------------------------------------------
  ! Record C API
  !---------------------------------------------------------------------

  function wpsim_record_create() result(ptr) bind(C, name='wpsim_record_create')
    type(c_ptr) :: ptr
    type(wpsim_record), pointer :: rec
    allocate(rec)
    ptr = c_loc(rec)
  end function wpsim_record_create

  subroutine wpsim_record_destroy(ptr) bind(C, name='wpsim_record_destroy')
    type(c_ptr), intent(in), value :: ptr
    type(wpsim_record), pointer :: rec
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, rec)
    deallocate(rec)
  end subroutine wpsim_record_destroy

  function wpsim_record_get_meta(rec_ptr, meta, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_record_get_meta')
    type(c_ptr),               intent(in), value :: rec_ptr, errmsg_ptr
    type(wpsim_record_meta_c), intent(out)       :: meta
    integer(c_int32_t),        intent(in), value :: errmsg_len
    integer(c_int32_t)                           :: rc

    type(wpsim_record), pointer :: rec
    type(wpsim_proj)            :: pf

    if (.not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_record handle.')
      return
    end if

    call c_f_pointer(rec_ptr, rec)
    meta%version = rec%get_version()
    meta%nx      = rec%get_nx()
    meta%ny      = rec%get_ny()
    meta%xlvl    = rec%get_xlvl()
    meta%xfcst   = rec%get_xfcst()
    call f_string_to_c_array(rec%get_name(),       meta%field)
    call f_string_to_c_array(rec%get_hdate(),      meta%hdate)
    call f_string_to_c_array(rec%get_units(),      meta%units)
    call f_string_to_c_array(rec%get_map_source(), meta%map_source)
    call f_string_to_c_array(rec%get_desc(),       meta%desc)
    if (rec%has_slab()) then
      meta%has_slab = 1_c_int32_t
    else
      meta%has_slab = 0_c_int32_t
    end if
    pf = rec%get_proj()
    call proj_f_to_c(pf, meta%proj)
    rc = WPSIM_OK
    call write_c_errmsg(errmsg_ptr, errmsg_len, '')
  end function wpsim_record_get_meta

  function wpsim_record_get_slab_copy(rec_ptr, buf_ptr, n_elems, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_record_get_slab_copy')
    type(c_ptr),        intent(in), value :: rec_ptr, buf_ptr, errmsg_ptr
    integer(c_int64_t), intent(in), value :: n_elems
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_record), pointer :: rec
    real(wp), pointer           :: view(:, :), dst(:, :)
    integer(i64)                :: needed

    if (.not. c_associated(rec_ptr) .or. .not. c_associated(buf_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null record or output buffer pointer.')
      return
    end if

    call c_f_pointer(rec_ptr, rec)
    view => rec%slab_view()
    if (.not. associated(view)) then
      rc = WPSIM_ERR_STATE
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Record slab is not loaded.')
      return
    end if

    needed = int(size(view, 1), i64) * int(size(view, 2), i64)
    if (n_elems < needed) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Output buffer is smaller than nx * ny.')
      return
    end if

    call c_f_pointer(buf_ptr, dst, [size(view, 1), size(view, 2)])
    dst = view
    rc = WPSIM_OK
    call write_c_errmsg(errmsg_ptr, errmsg_len, '')
  end function wpsim_record_get_slab_copy

  function wpsim_record_slab_ptr(rec_ptr) result(ptr) bind(C, name='wpsim_record_slab_ptr')
    type(c_ptr), intent(in), value :: rec_ptr
    type(c_ptr)                    :: ptr
    type(wpsim_record), pointer    :: rec
    real(wp), pointer              :: view(:, :)

    ptr = c_null_ptr
    if (.not. c_associated(rec_ptr)) return
    call c_f_pointer(rec_ptr, rec)
    view => rec%slab_view()
    if (associated(view)) then
      if (size(view) > 0) ptr = c_loc(view(1, 1))
    end if
  end function wpsim_record_slab_ptr

  !---------------------------------------------------------------------
  ! File C API
  !---------------------------------------------------------------------

  function wpsim_file_create() result(ptr) bind(C, name='wpsim_file_create')
    type(c_ptr) :: ptr
    type(wpsim_file), pointer :: f
    allocate(f)
    ptr = c_loc(f)
  end function wpsim_file_create

  subroutine wpsim_file_destroy(ptr) bind(C, name='wpsim_file_destroy')
    type(c_ptr), intent(in), value :: ptr
    type(wpsim_file), pointer :: f
    integer(ip) :: lstat
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, f)
    call f%close(stat=lstat)
    deallocate(f)
  end subroutine wpsim_file_destroy

  function wpsim_file_open(ptr, file_c, mode_c, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_open')
    type(c_ptr),        intent(in), value :: ptr, file_c, mode_c, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    if (c_associated(mode_c)) then
      call f%open(file=c_ptr_to_f_string(file_c), mode=c_ptr_to_f_string(mode_c), &
                  stat=rc, errmsg=lerrmsg)
    else
      call f%open(file=c_ptr_to_f_string(file_c), stat=rc, errmsg=lerrmsg)
    end if
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_open

  function wpsim_file_close(ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_close')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call f%close(stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_close

  function wpsim_file_rewind(ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_rewind')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call f%rewind(stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_rewind

  function wpsim_file_tell(ptr, pos, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_tell')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int64_t), intent(out)       :: pos
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    character(len=256)        :: lerrmsg

    pos = -1_c_int64_t
    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call f%tell(pos, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_tell

  function wpsim_file_read_next(ptr, rec_ptr, eof_flag, read_slab, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_read_next')
    type(c_ptr),        intent(in), value :: ptr, rec_ptr, errmsg_ptr
    integer(c_int32_t), intent(out)       :: eof_flag
    integer(c_int32_t), intent(in), value :: read_slab, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file),   pointer :: f
    type(wpsim_record), pointer :: rec
    logical                     :: eof_f
    character(len=256)          :: lerrmsg

    eof_flag = 0_c_int32_t
    if (.not. c_associated(ptr) .or. .not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null file or record handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call c_f_pointer(rec_ptr, rec)
    call f%read_next(rec, eof=eof_f, stat=rc, errmsg=lerrmsg, read_slab=(read_slab /= 0_c_int32_t))
    if (eof_f) eof_flag = 1_c_int32_t
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_read_next

  function wpsim_file_read_at(ptr, pos, rec_ptr, read_slab, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_read_at')
    type(c_ptr),        intent(in), value :: ptr, rec_ptr, errmsg_ptr
    integer(c_int64_t), intent(in), value :: pos
    integer(c_int32_t), intent(in), value :: read_slab, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file),   pointer :: f
    type(wpsim_record), pointer :: rec
    character(len=256)          :: lerrmsg

    if (.not. c_associated(ptr) .or. .not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null file or record handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call c_f_pointer(rec_ptr, rec)
    call f%read_at(pos, rec, stat=rc, errmsg=lerrmsg, read_slab=(read_slab /= 0_c_int32_t))
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_read_at

  function wpsim_file_read_all(ptr, read_slab, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_read_all')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: read_slab, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call f%read(stat=rc, errmsg=lerrmsg, read_slab=(read_slab /= 0_c_int32_t))
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_read_all

  function wpsim_file_num_records(ptr) result(n) bind(C, name='wpsim_file_num_records')
    type(c_ptr), intent(in), value :: ptr
    integer(c_int32_t)             :: n
    type(wpsim_file), pointer      :: f

    n = 0_c_int32_t
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, f)
    n = f%num_records()
  end function wpsim_file_num_records

  function wpsim_file_get_record(ptr, idx, rec_ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_get_record')
    type(c_ptr),        intent(in), value :: ptr, rec_ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: idx, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_file),   pointer :: f
    type(wpsim_record), pointer :: rec
    character(len=256)          :: lerrmsg

    if (.not. c_associated(ptr) .or. .not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null file or record handle.')
      return
    end if
    call c_f_pointer(ptr, f)
    call c_f_pointer(rec_ptr, rec)
    call f%get_record(idx, rec, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_get_record

  function wpsim_file_write_2d(ptr, proj_c, field_c, hdate_c, nx, ny, slab_ptr, &
                               has_xlvl, xlvl, units_c, map_source_c, desc_c,   &
                               has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_write_2d')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, has_xlvl, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xlvl, xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    type(wpsim_proj)          :: pf
    type(wpsim_field2d)       :: fld
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)

    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_field2d_from_c(field_c, hdate_c, nx, ny, slab_ptr, has_xlvl, xlvl, &
                                units_c, map_source_c, desc_c, has_xfcst, xfcst,    &
                                fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call f%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_write_2d

  function wpsim_file_write_3d(ptr, proj_c, field_c, hdate_c, nx, ny, nz, slab_ptr, &
                               has_levels, levels_ptr, units_c, map_source_c,       &
                               desc_c, has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_write_3d')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr, levels_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, nz, has_levels, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    type(wpsim_proj)          :: pf
    type(wpsim_field3d)       :: fld
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)

    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_field3d_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, has_levels, levels_ptr, &
                                units_c, map_source_c, desc_c, has_xfcst, xfcst,                &
                                fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call f%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_write_3d

  function wpsim_file_write_soil(ptr, proj_c, field_c, hdate_c, nx, ny, nz, slab_ptr, &
                                 layers_ptr, layer_stride, units_c, map_source_c,     &
                                 desc_c, has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_file_write_soil')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr, layers_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, nz, layer_stride, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_file), pointer :: f
    type(wpsim_proj)          :: pf
    type(wpsim_field3d_soil)  :: fld
    character(len=256)        :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_file handle.')
      return
    end if
    call c_f_pointer(ptr, f)

    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_soil_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, layers_ptr, layer_stride, &
                             units_c, map_source_c, desc_c, has_xfcst, xfcst,                  &
                             fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call f%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_file_write_soil

  !---------------------------------------------------------------------
  ! Dataset C API
  !---------------------------------------------------------------------

  function wpsim_dataset_create() result(ptr) bind(C, name='wpsim_dataset_create')
    type(c_ptr) :: ptr
    type(wpsim_dataset), pointer :: ds
    allocate(ds)
    ptr = c_loc(ds)
  end function wpsim_dataset_create

  subroutine wpsim_dataset_destroy(ptr) bind(C, name='wpsim_dataset_destroy')
    type(c_ptr), intent(in), value :: ptr
    type(wpsim_dataset), pointer :: ds
    integer(ip) :: lstat
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, ds)
    call ds%close(stat=lstat)
    deallocate(ds)
  end subroutine wpsim_dataset_destroy

  function wpsim_dataset_open_files(ptr, files_ptr, nfiles, path_stride, mode_c, &
                                    errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_open_files')
    type(c_ptr),        intent(in), value :: ptr, files_ptr, mode_c, errmsg_ptr
    integer(c_int32_t), intent(in), value :: nfiles, path_stride, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer                 :: ds
    character(kind=c_char), pointer              :: raw(:, :)
    character(len=MAX_FILENAME_LEN), allocatable :: fpaths(:)
    character(len=256)                           :: lerrmsg
    integer :: i

    if (.not. c_associated(ptr) .or. .not. c_associated(files_ptr) .or. &
        nfiles <= 0_c_int32_t .or. path_stride <= 0_c_int32_t) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Invalid dataset handle or files array.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call c_f_pointer(files_ptr, raw, [int(path_stride), int(nfiles)])
    allocate(fpaths(nfiles))
    do i = 1, int(nfiles)
      fpaths(i) = c_array_to_f_string(raw(:, i))
    end do

    if (c_associated(mode_c)) then
      call ds%open(files=fpaths, mode=c_ptr_to_f_string(mode_c), stat=rc, errmsg=lerrmsg)
    else
      call ds%open(files=fpaths, mode='r', stat=rc, errmsg=lerrmsg)
    end if
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_open_files

  function wpsim_dataset_open_write(ptr, dir_c, prefix_c, date_len, mode_c, &
                                    errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_open_write')
    type(c_ptr),        intent(in), value :: ptr, dir_c, prefix_c, mode_c, errmsg_ptr
    integer(c_int32_t), intent(in), value :: date_len, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    character(len=:), allocatable :: pref, mstr
    character(len=256)            :: lerrmsg

    if (.not. c_associated(ptr) .or. .not. c_associated(dir_c)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null dataset handle or output dir.')
      return
    end if
    call c_f_pointer(ptr, ds)

    if (c_associated(prefix_c)) then
      pref = c_ptr_to_f_string(prefix_c)
    else
      pref = 'FILE:'
    end if
    if (c_associated(mode_c)) then
      mstr = c_ptr_to_f_string(mode_c)
    else
      mstr = 'w'
    end if

    call ds%open(dir=c_ptr_to_f_string(dir_c), prefix=pref, date_len=date_len, &
                 mode=mstr, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_open_write

  function wpsim_dataset_close(ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_close')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call ds%close(stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_close

  function wpsim_dataset_index(ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_index')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call ds%index(stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_index

  function wpsim_dataset_num_records(ptr) result(n) bind(C, name='wpsim_dataset_num_records')
    type(c_ptr), intent(in), value :: ptr
    integer(c_int32_t)             :: n
    type(wpsim_dataset), pointer   :: ds

    n = 0_c_int32_t
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, ds)
    n = ds%num_records()
  end function wpsim_dataset_num_records

  function wpsim_dataset_get_index_entry(ptr, idx, entry_c, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_get_index_entry')
    type(c_ptr),               intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t),        intent(in), value :: idx, errmsg_len
    type(wpsim_index_entry_c), intent(out)       :: entry_c
    integer(c_int32_t)                           :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_index_entry)      :: ef
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call ds%get_index_entry(idx, ef, stat=rc, errmsg=lerrmsg)
    if (rc == WPSIM_OK) then
      entry_c%file_idx    = ef%file_idx
      entry_c%byte_offset = ef%byte_offset
      entry_c%nx          = ef%nx
      entry_c%ny          = ef%ny
      entry_c%iproj       = ef%iproj
      entry_c%xlvl        = ef%xlvl
      entry_c%xfcst       = ef%xfcst
      call f_string_to_c_array(ef%hdate,      entry_c%hdate)
      call f_string_to_c_array(ef%field,      entry_c%field)
      call f_string_to_c_array(ef%units,      entry_c%units)
      call f_string_to_c_array(ef%map_source, entry_c%map_source)
      call f_string_to_c_array(ef%desc,       entry_c%desc)
    end if
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_get_index_entry

  function wpsim_dataset_get_record(ptr, idx, rec_ptr, read_slab, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_get_record')
    type(c_ptr),        intent(in), value :: ptr, rec_ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: idx, read_slab, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_record),  pointer :: rec
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr) .or. .not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null dataset or record handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call c_f_pointer(rec_ptr, rec)
    call ds%get_record(idx, rec, stat=rc, errmsg=lerrmsg, read_slab=(read_slab /= 0_c_int32_t))
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_get_record

  function wpsim_dataset_read_next(ptr, rec_ptr, eof_flag, read_slab, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_read_next')
    type(c_ptr),        intent(in), value :: ptr, rec_ptr, errmsg_ptr
    integer(c_int32_t), intent(out)       :: eof_flag
    integer(c_int32_t), intent(in), value :: read_slab, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_record),  pointer :: rec
    logical                      :: eof_f
    character(len=256)           :: lerrmsg

    eof_flag = 0_c_int32_t
    if (.not. c_associated(ptr) .or. .not. c_associated(rec_ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null dataset or record handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call c_f_pointer(rec_ptr, rec)
    call ds%read_next(rec, eof=eof_f, stat=rc, errmsg=lerrmsg, read_slab=(read_slab /= 0_c_int32_t))
    if (eof_f) eof_flag = 1_c_int32_t
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_read_next

  function wpsim_dataset_rewind(ptr, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_rewind')
    type(c_ptr),        intent(in), value :: ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call ds%rewind(stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_rewind

  function wpsim_dataset_write_2d(ptr, proj_c, field_c, hdate_c, nx, ny, slab_ptr, &
                                  has_xlvl, xlvl, units_c, map_source_c, desc_c,   &
                                  has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_write_2d')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, has_xlvl, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xlvl, xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_proj)             :: pf
    type(wpsim_field2d)          :: fld
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_field2d_from_c(field_c, hdate_c, nx, ny, slab_ptr, has_xlvl, xlvl, &
                                units_c, map_source_c, desc_c, has_xfcst, xfcst,    &
                                fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call ds%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_write_2d

  function wpsim_dataset_write_3d(ptr, proj_c, field_c, hdate_c, nx, ny, nz, slab_ptr, &
                                  has_levels, levels_ptr, units_c, map_source_c,       &
                                  desc_c, has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_write_3d')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr, levels_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, nz, has_levels, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_proj)             :: pf
    type(wpsim_field3d)          :: fld
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_field3d_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, has_levels, levels_ptr, &
                                units_c, map_source_c, desc_c, has_xfcst, xfcst,                &
                                fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call ds%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_write_3d

  function wpsim_dataset_write_soil(ptr, proj_c, field_c, hdate_c, nx, ny, nz, slab_ptr, &
                                    layers_ptr, layer_stride, units_c, map_source_c,     &
                                    desc_c, has_xfcst, xfcst, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_write_soil')
    type(c_ptr),        intent(in), value :: ptr, field_c, hdate_c, slab_ptr, layers_ptr
    type(c_ptr),        intent(in), value :: units_c, map_source_c, desc_c, errmsg_ptr
    type(wpsim_proj_c), intent(in)        :: proj_c
    integer(c_int32_t), intent(in), value :: nx, ny, nz, layer_stride, has_xfcst, errmsg_len
    real(c_float),      intent(in), value :: xfcst
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer :: ds
    type(wpsim_proj)             :: pf
    type(wpsim_field3d_soil)     :: fld
    character(len=256)           :: lerrmsg

    if (.not. c_associated(ptr)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null wpsim_dataset handle.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call proj_c_to_f(proj_c, pf, rc, lerrmsg)
    if (rc == WPSIM_OK) then
      call build_soil_from_c(field_c, hdate_c, nx, ny, nz, slab_ptr, layers_ptr, layer_stride, &
                             units_c, map_source_c, desc_c, has_xfcst, xfcst,                  &
                             fld, rc, lerrmsg)
    end if
    if (rc == WPSIM_OK) call ds%write(pf, fld, stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_write_soil

  function wpsim_dataset_num_written_files(ptr) result(n) &
      bind(C, name='wpsim_dataset_num_written_files')
    type(c_ptr), intent(in), value :: ptr
    integer(c_int32_t)             :: n
    type(wpsim_dataset), pointer   :: ds

    n = 0_c_int32_t
    if (.not. c_associated(ptr)) return
    call c_f_pointer(ptr, ds)
    n = ds%num_written_files()
  end function wpsim_dataset_num_written_files

  function wpsim_dataset_get_written_file(ptr, idx, buf_ptr, buf_len, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_dataset_get_written_file')
    type(c_ptr),        intent(in), value :: ptr, buf_ptr, errmsg_ptr
    integer(c_int32_t), intent(in), value :: idx, buf_len, errmsg_len
    integer(c_int32_t)                    :: rc

    type(wpsim_dataset), pointer                 :: ds
    character(len=MAX_FILENAME_LEN), allocatable :: paths(:)
    character(kind=c_char), pointer              :: out_buf(:)
    character(len=256)                           :: lerrmsg

    if (.not. c_associated(ptr) .or. .not. c_associated(buf_ptr) .or. buf_len <= 0_c_int32_t) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Invalid dataset handle or output buffer.')
      return
    end if
    call c_f_pointer(ptr, ds)
    call ds%get_written_files(paths, stat=rc, errmsg=lerrmsg)
    if (rc == WPSIM_OK) then
      if (idx < 1_c_int32_t .or. idx > int(size(paths), c_int32_t)) then
        rc = WPSIM_ERR_STATE
        lerrmsg = 'Written file index out of bounds.'
      else
        call c_f_pointer(buf_ptr, out_buf, [int(buf_len)])
        call f_string_to_c_array(paths(idx), out_buf)
      end if
    end if
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_dataset_get_written_file

  !---------------------------------------------------------------------
  ! Interpolation C API
  !---------------------------------------------------------------------

  function wpsim_interpolate_single_c(file1_c, file2_c, target_date_c, out_file_c, &
                                      strict, tol, errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_interpolate_single')
    type(c_ptr),        intent(in), value :: file1_c, file2_c, target_date_c, out_file_c, errmsg_ptr
    integer(c_int32_t), intent(in), value :: strict, errmsg_len
    real(c_float),      intent(in), value :: tol
    integer(c_int32_t)                    :: rc

    character(len=256) :: lerrmsg

    if (.not. c_associated(file1_c) .or. .not. c_associated(file2_c) .or. &
        .not. c_associated(target_date_c) .or. .not. c_associated(out_file_c)) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Null argument passed to wpsim_interpolate_single.')
      return
    end if

    call wpsim_interpolate(c_ptr_to_f_string(file1_c), c_ptr_to_f_string(file2_c), &
                           c_ptr_to_f_string(target_date_c),                       &
                           out_file=c_ptr_to_f_string(out_file_c),                 &
                           strict=(strict /= 0_c_int32_t), tol=tol,                &
                           stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_interpolate_single_c

  function wpsim_interpolate_multi_c(file1_c, file2_c, dates_ptr, ndates, date_stride, &
                                     out_dir_c, prefix_c, date_len, strict, tol,       &
                                     errmsg_ptr, errmsg_len) result(rc) &
      bind(C, name='wpsim_interpolate_multi')
    type(c_ptr),        intent(in), value :: file1_c, file2_c, dates_ptr, out_dir_c, prefix_c, errmsg_ptr
    integer(c_int32_t), intent(in), value :: ndates, date_stride, date_len, strict, errmsg_len
    real(c_float),      intent(in), value :: tol
    integer(c_int32_t)                    :: rc

    character(kind=c_char), pointer :: raw(:, :)
    character(len=24), allocatable  :: tdates(:)
    character(len=:), allocatable   :: pref
    character(len=256)              :: lerrmsg
    integer :: i

    if (.not. c_associated(file1_c) .or. .not. c_associated(file2_c) .or. &
        .not. c_associated(dates_ptr) .or. .not. c_associated(out_dir_c) .or. &
        ndates <= 0_c_int32_t .or. date_stride <= 0_c_int32_t) then
      rc = WPSIM_ERR_INVALID_ARG
      call write_c_errmsg(errmsg_ptr, errmsg_len, 'Invalid argument passed to wpsim_interpolate_multi.')
      return
    end if

    call c_f_pointer(dates_ptr, raw, [int(date_stride), int(ndates)])
    allocate(tdates(ndates))
    do i = 1, int(ndates)
      tdates(i) = c_array_to_f_string(raw(:, i))
    end do

    if (c_associated(prefix_c)) then
      pref = c_ptr_to_f_string(prefix_c)
    else
      pref = 'FILE:'
    end if

    call wpsim_interpolate(c_ptr_to_f_string(file1_c), c_ptr_to_f_string(file2_c), &
                           tdates, out_dir=c_ptr_to_f_string(out_dir_c),           &
                           prefix=pref, date_len=date_len,                         &
                           strict=(strict /= 0_c_int32_t), tol=tol,                &
                           stat=rc, errmsg=lerrmsg)
    call write_c_errmsg(errmsg_ptr, errmsg_len, lerrmsg)
  end function wpsim_interpolate_multi_c

end module wpsim_c_api
