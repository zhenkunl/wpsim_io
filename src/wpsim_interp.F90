module wpsim_interp_mod
!-----------------------------------------------------------------------
! Temporal linear interpolation between two WPS Intermediate Format v5
! files to generate one or more intermediate-time files.
!
! Design highlights:
! - Exact Gregorian civil calendar arithmetic (int64 seconds) supporting
!   leap years, month rollovers, and year boundaries.
! - Matches records between file1 and file2 by (field, xlvl) regardless
!   of record order; validates consistent grid dimensions & projection.
! - Streams one matched slab pair at a time (O(nx * ny) RAM) and writes
!   multiple target timestamps in batches (<= 32 open output FDs).
! - Supports strict (default .true.) vs intersection (strict=.false.)
!   record matching, and abort-free optional stat/errmsg error handling.
!-----------------------------------------------------------------------
  use iso_fortran_env,  only: real64
  use wpsim_constants,  only: ip, i64, wp, MAX_FILENAME_LEN,                    &
                              WPSIM_OK, WPSIM_ERR_IO, WPSIM_ERR_FORMAT,         &
                              WPSIM_ERR_INVALID_ARG, WPSIM_ERR_NOT_FOUND
  use wpsim_projection, only: wpsim_proj
  use wpsim_fields,     only: wpsim_field2d, wpsim_record
  use wpsim_files,      only: wpsim_file
  use wpsim_utils,      only: wpsim_set_ok, wpsim_handle_error,                 &
                              wpsim_validate_date_len, wpsim_join_wps_path,     &
                              wpsim_parse_hdate_seconds
  implicit none
  private

  real(wp),    parameter :: DEFAULT_LEVEL_TOL = 1.0e-3_wp
  integer(ip), parameter :: MAX_OPEN_OUT      = 32_ip

  type :: scan_entry
    integer(i64)      :: byte_offset = 0_i64
    character(len=24) :: hdate       = ''
    character(len=9)  :: field       = ''
    real(wp)          :: xlvl        = 0.0_wp
    integer(ip)       :: nx          = 0_ip
    integer(ip)       :: ny          = 0_ip
    integer(ip)       :: iproj       = 0_ip
  end type scan_entry

  interface wpsim_interpolate
    module procedure interpolate_single_file
    module procedure interpolate_multi_files
  end interface wpsim_interpolate

  public :: wpsim_interpolate

contains

  !---------------------------------------------------------------------
  ! Header scanning & record pairing
  !---------------------------------------------------------------------

  subroutine scan_file_headers(f, filename, entries, nentries, stat, errmsg)
    type(wpsim_file),              intent(inout)         :: f
    character(len=*),              intent(in)            :: filename
    type(scan_entry), allocatable, intent(out)           :: entries(:)
    integer(ip),                   intent(out)           :: nentries
    integer(ip),                   intent(out), optional :: stat
    character(len=*),              intent(out), optional :: errmsg

    integer(ip), parameter        :: INITIAL_CAP = 64_ip
    integer(ip)                   :: cap, count, lstat
    integer(i64)                  :: pos_before
    logical                       :: eof
    type(wpsim_record)            :: rec
    type(wpsim_proj)              :: proj
    character(len=256)            :: lerrmsg
    type(scan_entry), allocatable :: buf(:), grown(:)

    call wpsim_set_ok(stat, errmsg)
    nentries = 0_ip

    call f%rewind(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, 'Failed rewinding "' // trim(filename) // '": ' // trim(lerrmsg), &
                              stat, errmsg)
      return
    end if

    cap   = INITIAL_CAP
    count = 0_ip
    allocate(buf(cap))

    do
      call f%tell(pos_before, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      call f%read_next(rec, eof=eof, stat=lstat, errmsg=lerrmsg, read_slab=.false.)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, 'Failed scanning "' // trim(filename) // '": ' // trim(lerrmsg), &
                                stat, errmsg)
        return
      end if
      if (eof) exit

      if (count == cap) then
        allocate(grown(cap * 2_ip))
        grown(1:count) = buf(1:count)
        call move_alloc(grown, buf)
        cap = cap * 2_ip
      end if

      count = count + 1_ip
      proj = rec%get_proj()
      buf(count)%byte_offset = pos_before
      buf(count)%hdate       = rec%get_hdate()
      buf(count)%field       = rec%get_name()
      buf(count)%xlvl        = rec%get_xlvl()
      buf(count)%nx          = rec%get_nx()
      buf(count)%ny          = rec%get_ny()
      buf(count)%iproj       = proj%iproj
    end do

    nentries = count
    if (count > 0_ip) then
      allocate(entries(count))
      entries(1:count) = buf(1:count)
    else
      allocate(entries(0))
    end if
  end subroutine scan_file_headers

  !---------------------------------------------------------------------
  ! Core interpolation engine (handles 1 or N target timestamps)
  !---------------------------------------------------------------------

  subroutine interpolate_core(file1, file2, target_dates, out_files, strict, tol, stat, errmsg)
    character(len=*), intent(in)            :: file1
    character(len=*), intent(in)            :: file2
    character(len=*), intent(in)            :: target_dates(:)
    character(len=*), intent(in)            :: out_files(:)
    logical,          intent(in),  optional :: strict
    real(wp),         intent(in),  optional :: tol
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    logical                       :: strict_match
    real(wp)                      :: level_tol
    integer(ip)                   :: nt, n1, n2, npairs, i, j, p, b0, b1, bn, k, lstat
    type(wpsim_file)              :: f1, f2
    type(wpsim_file), allocatable :: fout(:)
    type(scan_entry), allocatable :: e1(:), e2(:)
    logical,          allocatable :: matched2(:)
    integer(ip),      allocatable :: pair1(:), pair2(:)
    character(len=24), allocatable :: norm_targets(:)
    real(real64),     allocatable :: t_targets(:)
    character(len=24)             :: norm1, norm2
    real(real64)                  :: t1, t2, tmin, tmax, w
    type(wpsim_record), target    :: rec1, rec2
    type(wpsim_proj)              :: proj1, proj2
    type(wpsim_field2d)           :: fld_out
    real(wp), pointer             :: s1(:, :), s2(:, :)
    real(wp), allocatable         :: slab_out(:, :)
    real(wp)                      :: xfcst_out
    character(len=256)            :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    strict_match = .true.
    if (present(strict)) strict_match = strict

    level_tol = DEFAULT_LEVEL_TOL
    if (present(tol)) level_tol = tol

    nt = int(size(target_dates), ip)
    if (nt <= 0_ip .or. size(out_files) /= nt) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'target_dates(:) and out_files(:) must be non-empty and have the same length.', &
        stat, errmsg)
      return
    end if

    ! Parse and validate all target timestamps up front
    allocate(norm_targets(nt), t_targets(nt))
    do k = 1_ip, nt
      call wpsim_parse_hdate_seconds(target_dates(k), norm_targets(k), t_targets(k), &
                                  stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end do

    ! Open and scan headers of both endpoint files
    call f1%open(file=trim(file1), mode='r', stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    call f2%open(file=trim(file2), mode='r', stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    call scan_file_headers(f1, file1, e1, n1, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    call scan_file_headers(f2, file2, e2, n2, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (n1 == 0_ip .or. n2 == 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
        'Cannot interpolate: one or both input files contain zero records.', stat, errmsg)
      return
    end if

    ! Match records by (field, xlvl)
    allocate(matched2(n2), pair1(n1), pair2(n1))
    matched2 = .false.
    npairs   = 0_ip

    do i = 1_ip, n1
      j = 0_ip
      do p = 1_ip, n2
        if (matched2(p)) cycle
        if (trim(e1(i)%field) == trim(e2(p)%field) .and. &
            abs(e1(i)%xlvl - e2(p)%xlvl) <= level_tol) then
          j = p
          exit
        end if
      end do

      if (j == 0_ip) then
        if (strict_match) then
          call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
            'Record "' // trim(e1(i)%field) // '" from "' // trim(file1) // &
            '" has no matching (field, xlvl) record in "' // trim(file2) // '".', &
            stat, errmsg)
          return
        end if
        cycle
      end if

      if (e1(i)%nx /= e2(j)%nx .or. e1(i)%ny /= e2(j)%ny .or. e1(i)%iproj /= e2(j)%iproj) then
        call wpsim_handle_error(WPSIM_ERR_FORMAT, &
          'Grid dimensions or projection mismatch for field "' // trim(e1(i)%field) // '".', &
          stat, errmsg)
        return
      end if

      ! Validate endpoint timestamps & target range before writing any output
      call wpsim_parse_hdate_seconds(e1(i)%hdate, norm1, t1, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, 'Invalid hdate in "' // trim(file1) // '": ' // trim(lerrmsg), &
                                stat, errmsg)
        return
      end if
      call wpsim_parse_hdate_seconds(e2(j)%hdate, norm2, t2, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, 'Invalid hdate in "' // trim(file2) // '": ' // trim(lerrmsg), &
                                stat, errmsg)
        return
      end if

      if (abs(t2 - t1) <= 0.0_real64) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Endpoint files have identical hdate ("' // trim(norm1) // '"); cannot interpolate.', &
          stat, errmsg)
        return
      end if

      tmin = min(t1, t2)
      tmax = max(t1, t2)
      do k = 1_ip, nt
        if (t_targets(k) < tmin .or. t_targets(k) > tmax) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'Target date "' // trim(norm_targets(k)) // '" lies outside endpoint range [' // &
            trim(norm1) // ', ' // trim(norm2) // '].', stat, errmsg)
          return
        end if
      end do

      matched2(j)   = .true.
      npairs        = npairs + 1_ip
      pair1(npairs) = i
      pair2(npairs) = j
    end do

    if (strict_match .and. any(.not. matched2)) then
      do j = 1_ip, n2
        if (.not. matched2(j)) then
          call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
            'Record "' // trim(e2(j)%field) // '" from "' // trim(file2) // &
            '" has no matching (field, xlvl) record in "' // trim(file1) // '".', &
            stat, errmsg)
          return
        end if
      end do
    end if

    if (npairs == 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
        'No common (field, xlvl) records found between input files.', stat, errmsg)
      return
    end if

    ! Process output files in batches of up to MAX_OPEN_OUT FDs
    b0 = 1_ip
    do while (b0 <= nt)
      b1 = min(nt, b0 + MAX_OPEN_OUT - 1_ip)
      bn = b1 - b0 + 1_ip

      allocate(fout(bn))
      do k = 1_ip, bn
        call fout(k)%open(file=trim(out_files(b0 + k - 1_ip)), mode='w', stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          deallocate(fout)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
      end do

      do p = 1_ip, npairs
        i = pair1(p)
        j = pair2(p)

        call f1%read_at(e1(i)%byte_offset, rec1, stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          deallocate(fout)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if

        call f2%read_at(e2(j)%byte_offset, rec2, stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          deallocate(fout)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if

        proj1 = rec1%get_proj()
        proj2 = rec2%get_proj()
        if (trim(proj1%startloc) /= trim(proj2%startloc) .or. &
            (proj1%is_wind_grid_rel .neqv. proj2%is_wind_grid_rel)) then
          deallocate(fout)
          call wpsim_handle_error(WPSIM_ERR_FORMAT, &
            'Projection startloc or wind-rotation flag mismatch for field "' // &
            trim(e1(i)%field) // '".', stat, errmsg)
          return
        end if

        call wpsim_parse_hdate_seconds(e1(i)%hdate, norm1, t1, stat=lstat, errmsg=lerrmsg)
        call wpsim_parse_hdate_seconds(e2(j)%hdate, norm2, t2, stat=lstat, errmsg=lerrmsg)

        s1 => rec1%slab_view()
        s2 => rec2%slab_view()
        if (.not. allocated(slab_out)) then
          allocate(slab_out(e1(i)%nx, e1(i)%ny))
        else if (size(slab_out, 1) /= e1(i)%nx .or. size(slab_out, 2) /= e1(i)%ny) then
          deallocate(slab_out)
          allocate(slab_out(e1(i)%nx, e1(i)%ny))
        end if

        do k = 1_ip, bn
          w = (t_targets(b0 + k - 1_ip) - t1) / (t2 - t1)
          slab_out  = real(1.0_real64 - w, wp) * s1 + real(w, wp) * s2
          xfcst_out = real((1.0_real64 - w) * real(rec1%get_xfcst(), real64) + &
                           w * real(rec2%get_xfcst(), real64), wp)

          call fld_out%init(field=rec1%get_name(),                                  &
                            hdate=trim(norm_targets(b0 + k - 1_ip)),                &
                            slab=slab_out,                                          &
                            xlvl=rec1%get_xlvl(),                                   &
                            units=rec1%get_units(),                                 &
                            map_source=rec1%get_map_source(),                       &
                            desc=rec1%get_desc(),                                   &
                            xfcst=xfcst_out,                                        &
                            stat=lstat, errmsg=lerrmsg)
          if (lstat /= WPSIM_OK) then
            deallocate(fout)
            call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
            return
          end if

          call fout(k)%write(proj1, fld_out, stat=lstat, errmsg=lerrmsg)
          if (lstat /= WPSIM_OK) then
            deallocate(fout)
            call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
            return
          end if
        end do
      end do

      do k = 1_ip, bn
        call fout(k)%close(stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          deallocate(fout)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
      end do
      deallocate(fout)
      b0 = b1 + 1_ip
    end do

    call f1%close(stat=lstat, errmsg=lerrmsg)
    if (lstat == WPSIM_OK) call f2%close(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
    end if
  end subroutine interpolate_core

  !---------------------------------------------------------------------
  ! Public generic procedures: single-target & multi-target
  !---------------------------------------------------------------------

  subroutine interpolate_single_file(file1, file2, target_date, out_file, out_dir, &
                                     prefix, date_len, strict, tol, stat, errmsg)
    character(len=*), intent(in)            :: file1
    character(len=*), intent(in)            :: file2
    character(len=*), intent(in)            :: target_date
    character(len=*), intent(in),  optional :: out_file
    character(len=*), intent(in),  optional :: out_dir
    character(len=*), intent(in),  optional :: prefix
    integer(ip),      intent(in),  optional :: date_len
    logical,          intent(in),  optional :: strict
    real(wp),         intent(in),  optional :: tol
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    character(len=MAX_FILENAME_LEN) :: out_path, pref_use
    character(len=24)               :: norm_date
    real(real64)                    :: tsec
    integer(ip)                     :: dlen_use, lstat
    character(len=256)              :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (present(out_file)) then
      if (len_trim(out_file) == 0 .or. len_trim(out_file) > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'out_file must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      out_path = trim(out_file)
    else
      if (.not. present(out_dir)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Either out_file or out_dir must be provided.', stat, errmsg)
        return
      end if
      pref_use = 'FILE:'
      if (present(prefix)) pref_use = trim(prefix)
      dlen_use = 13_ip
      if (present(date_len)) then
        call wpsim_validate_date_len(date_len, stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
        dlen_use = date_len
      end if

      call wpsim_parse_hdate_seconds(target_date, norm_date, tsec, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      call wpsim_join_wps_path(out_dir, pref_use, norm_date, out_path, &
                               date_len=dlen_use, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end if

    call interpolate_core(file1, file2, [target_date], [out_path], &
                          strict=strict, tol=tol, stat=stat, errmsg=errmsg)
  end subroutine interpolate_single_file

  subroutine interpolate_multi_files(file1, file2, target_dates, out_dir, prefix, &
                                     date_len, strict, tol, stat, errmsg)
    character(len=*), intent(in)            :: file1
    character(len=*), intent(in)            :: file2
    character(len=*), intent(in)            :: target_dates(:)
    character(len=*), intent(in)            :: out_dir
    character(len=*), intent(in),  optional :: prefix
    integer(ip),      intent(in),  optional :: date_len
    logical,          intent(in),  optional :: strict
    real(wp),         intent(in),  optional :: tol
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    character(len=MAX_FILENAME_LEN)              :: pref_use
    character(len=MAX_FILENAME_LEN), allocatable :: out_paths(:)
    character(len=24)                            :: norm_date
    real(real64)                                 :: tsec
    integer(ip)                                  :: nt, k, dlen_use, lstat
    character(len=256)                           :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    nt = int(size(target_dates), ip)
    if (nt <= 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'target_dates(:) must contain at least one target date.', stat, errmsg)
      return
    end if

    pref_use = 'FILE:'
    if (present(prefix)) pref_use = trim(prefix)
    dlen_use = 13_ip
    if (present(date_len)) then
      call wpsim_validate_date_len(date_len, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
      dlen_use = date_len
    end if

    allocate(out_paths(nt))
    do k = 1_ip, nt
      call wpsim_parse_hdate_seconds(target_dates(k), norm_date, tsec, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
      call wpsim_join_wps_path(out_dir, pref_use, norm_date, out_paths(k), &
                               date_len=dlen_use, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end do

    call interpolate_core(file1, file2, target_dates, out_paths, &
                          strict=strict, tol=tol, stat=stat, errmsg=errmsg)
  end subroutine interpolate_multi_files

end module wpsim_interp_mod
