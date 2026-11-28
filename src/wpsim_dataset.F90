module wpsim_dataset_mod
!-----------------------------------------------------------------------
! Multi-file WPS Intermediate Format v5 dataset:
! - Single active file handle (lazy switching, O(1) open FDs)
! - Cross-file streaming (read_next / rewind)
! - Lazy byte-offset indexing (read_slab=.false.) & random access
! - High-level 3-D / 4-D array assembly: (nx,ny,nt), (nx,ny,nz), (nx,ny,nz,nt)
! - Multi-file writing routed automatically by field hdate
!-----------------------------------------------------------------------
  use wpsim_constants,  only: ip, i64, wp, MAX_FILENAME_LEN, UNDEF_INT,          &
                              WPSIM_MODE_CLOSED, WPSIM_MODE_READ,                &
                              WPSIM_MODE_WRITE,                                  &
                              WPSIM_OK, WPSIM_EOF, WPSIM_ERR_IO,                 &
                              WPSIM_ERR_FORMAT, WPSIM_ERR_INVALID_ARG,           &
                              WPSIM_ERR_STATE, WPSIM_ERR_NOT_FOUND,              &
                              wpsim_set_ok, wpsim_handle_error
  use wpsim_projection, only: wpsim_proj
  use wpsim_fields,     only: wpsim_field, wpsim_record, wpsim_normalize_hdate
  use wpsim_files,      only: wpsim_file
  implicit none
  private

  real(wp), parameter :: SPECIAL_LEVEL_MIN = 200000.0_wp
  real(wp), parameter :: DEFAULT_LEVEL_TOL = 1.0e-3_wp

  public :: wpsim_index_entry
  public :: wpsim_dataset

  type :: wpsim_index_entry
    integer(ip)       :: file_idx    = 0_ip
    integer(i64)      :: byte_offset = 0_i64
    character(len=24) :: hdate       = ''
    character(len=9)  :: field       = ''
    character(len=25) :: units       = ''
    character(len=32) :: map_source  = ''
    character(len=46) :: desc        = ''
    real(wp)          :: xlvl        = 0.0_wp
    real(wp)          :: xfcst       = 0.0_wp
    integer(ip)       :: nx          = 0_ip
    integer(ip)       :: ny          = 0_ip
    integer(ip)       :: iproj       = UNDEF_INT
  end type wpsim_index_entry

  type :: wpsim_dataset
    private
    logical                                        :: is_open           = .false.
    integer(ip)                                    :: mode              = WPSIM_MODE_CLOSED
    logical                                        :: is_append         = .false.
    integer(ip)                                    :: nfiles            = 0_ip
    character(len=MAX_FILENAME_LEN), allocatable   :: files(:)
    character(len=MAX_FILENAME_LEN)                :: out_dir           = ''
    character(len=MAX_FILENAME_LEN)                :: out_prefix        = 'FILE:'
    integer(ip)                                    :: date_len          = 13_ip
    integer(ip)                                    :: nwritten          = 0_ip
    character(len=MAX_FILENAME_LEN), allocatable   :: written_files(:)
    type(wpsim_file)                               :: active_file
    integer(ip)                                    :: active_file_idx   = 0_ip
    character(len=MAX_FILENAME_LEN)                :: active_write_path = ''
    integer(ip)                                    :: stream_file_idx   = 0_ip
    integer(i64)                                   :: stream_pos        = 1_i64
    logical                                        :: indexed           = .false.
    integer(ip)                                    :: nentries          = 0_ip
    type(wpsim_index_entry), allocatable           :: entries(:)
  contains
    procedure, public,  pass(self) :: open                => open_dataset
    procedure, public,  pass(self) :: close               => close_dataset
    procedure, public,  pass(self) :: is_opened           => dataset_is_opened
    procedure, public,  pass(self) :: num_files           => dataset_num_files
    procedure, public,  pass(self) :: num_written_files   => dataset_num_written_files
    procedure, public,  pass(self) :: get_written_files   => dataset_get_written_files
    procedure, public,  pass(self) :: rewind              => rewind_dataset
    procedure, public,  pass(self) :: read_next           => dataset_read_next
    procedure, public,  pass(self) :: index               => index_dataset
    procedure, public,  pass(self) :: num_records         => dataset_num_records
    procedure, public,  pass(self) :: get_index_entry     => dataset_get_index_entry
    procedure, public,  pass(self) :: find_records        => dataset_find_records
    procedure, public,  pass(self) :: get_record          => dataset_get_record
    procedure, public,  pass(self) :: read_field2d_series => dataset_read_field2d_series
    procedure, public,  pass(self) :: read_field3d        => dataset_read_field3d
    procedure, public,  pass(self) :: read_field4d        => dataset_read_field4d
    procedure, public,  pass(self) :: write               => dataset_write
    procedure, private, pass(self) :: ensure_read_file    => dataset_ensure_read_file
    procedure, private, pass(self) :: ensure_indexed      => dataset_ensure_indexed
    procedure, private, pass(self) :: reset_state         => dataset_reset_state
    final                          :: finalize_dataset
  end type wpsim_dataset

contains

  !---------------------------------------------------------------------
  ! Internal helpers
  !---------------------------------------------------------------------

  pure function to_lower_ascii(str) result(out)
    character(len=*), intent(in) :: str
    character(len=len(str))      :: out
    integer :: i, code

    out = str
    do i = 1, len(str)
      code = iachar(str(i:i))
      if (code >= iachar('A') .and. code <= iachar('Z')) then
        out(i:i) = achar(code + 32)
      end if
    end do
  end function to_lower_ascii

  subroutine join_wps_path(dir, prefix, date_str, out_path, stat, errmsg)
    character(len=*), intent(in)            :: dir
    character(len=*), intent(in)            :: prefix
    character(len=*), intent(in)            :: date_str
    character(len=MAX_FILENAME_LEN), intent(out) :: out_path
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer :: dlen, plen, tlen, total_len

    call wpsim_set_ok(stat, errmsg)
    out_path = ''

    dlen = len_trim(dir)
    plen = len_trim(prefix)
    tlen = len_trim(date_str)

    if (dlen == 0 .or. dlen > MAX_FILENAME_LEN) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Directory path must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
      return
    end if
    if (tlen == 0 .or. tlen > 19) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Date string must be non-empty and at most 19 characters.', stat, errmsg)
      return
    end if

    do while (dlen > 1)
      if (dir(dlen:dlen) /= '/') exit
      dlen = dlen - 1
    end do

    if (dlen == 1 .and. dir(1:1) == '/') then
      total_len = 1 + plen + tlen
      if (total_len > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Constructed filename exceeds MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      out_path = '/' // prefix(1:plen) // date_str(1:tlen)
    else
      total_len = dlen + 1 + plen + tlen
      if (total_len > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Constructed filename exceeds MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      out_path = dir(1:dlen) // '/' // prefix(1:plen) // date_str(1:tlen)
    end if
  end subroutine join_wps_path

  pure subroutine sort_hdates_asc(arr, n)
    character(len=24), intent(inout) :: arr(:)
    integer(ip),       intent(in)    :: n
    integer(ip)       :: i, j
    character(len=24) :: key

    do i = 2_ip, n
      key = arr(i)
      j = i - 1_ip
      do while (j >= 1_ip)
        if (arr(j) <= key) exit
        arr(j + 1_ip) = arr(j)
        j = j - 1_ip
      end do
      arr(j + 1_ip) = key
    end do
  end subroutine sort_hdates_asc

  pure subroutine sort_levels_desc(arr, n)
    real(wp),    intent(inout) :: arr(:)
    integer(ip), intent(in)    :: n
    integer(ip) :: i, j
    real(wp)    :: key

    do i = 2_ip, n
      key = arr(i)
      j = i - 1_ip
      do while (j >= 1_ip)
        if (arr(j) >= key) exit
        arr(j + 1_ip) = arr(j)
        j = j - 1_ip
      end do
      arr(j + 1_ip) = key
    end do
  end subroutine sort_levels_desc

  subroutine append_written_file(self, path)
    class(wpsim_dataset), intent(inout) :: self
    character(len=*),     intent(in)    :: path

    integer(ip) :: cap
    character(len=MAX_FILENAME_LEN), allocatable :: grown(:)

    if (.not. allocated(self%written_files)) then
      allocate(self%written_files(16))
    else if (self%nwritten == int(size(self%written_files), ip)) then
      cap = int(size(self%written_files), ip) * 2_ip
      allocate(grown(cap))
      grown(1:self%nwritten) = self%written_files(1:self%nwritten)
      call move_alloc(grown, self%written_files)
    end if
    self%nwritten = self%nwritten + 1_ip
    self%written_files(self%nwritten) = trim(path)
  end subroutine append_written_file

  pure logical function has_written_file(self, path)
    class(wpsim_dataset), intent(in) :: self
    character(len=*),     intent(in) :: path
    integer(ip) :: i

    has_written_file = .false.
    do i = 1_ip, self%nwritten
      if (trim(self%written_files(i)) == trim(path)) then
        has_written_file = .true.
        return
      end if
    end do
  end function has_written_file

  !---------------------------------------------------------------------
  ! Lifecycle: open / close / final
  !---------------------------------------------------------------------

  subroutine open_dataset(self, files, dir, dates, prefix, prefixes, mode, date_len, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    character(len=*),     intent(in),  optional :: files(:)
    character(len=*),     intent(in),  optional :: dir
    character(len=*),     intent(in),  optional :: dates(:)
    character(len=*),     intent(in),  optional :: prefix
    character(len=*),     intent(in),  optional :: prefixes(:)
    character(len=*),     intent(in),  optional :: mode
    integer(ip),          intent(in),  optional :: date_len
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip)        :: target_mode, lstat, i, j, k, npref, ndates, total
    logical            :: is_append, exist
    character(len=16)  :: mode_str
    character(len=MAX_FILENAME_LEN) :: path_tmp
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (self%is_open) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'wpsim_dataset is already open; call close() before open().', stat, errmsg)
      return
    end if

    is_append = .false.
    if (present(mode)) then
      if (len_trim(adjustl(mode)) == 0 .or. len_trim(adjustl(mode)) > len(mode_str)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Invalid dataset open mode "' // trim(mode) // '": expected "r"/"read", "w"/"write", or "a"/"append".', &
          stat, errmsg)
        return
      end if
      mode_str = to_lower_ascii(trim(adjustl(mode)))
    else
      mode_str = 'r'
    end if

    select case (trim(mode_str))
    case ('r', 'read')
      target_mode = WPSIM_MODE_READ
    case ('w', 'write')
      target_mode = WPSIM_MODE_WRITE
      is_append   = .false.
    case ('a', 'append')
      target_mode = WPSIM_MODE_WRITE
      is_append   = .true.
    case default
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Invalid dataset open mode "' // trim(mode_str) // '": expected "r"/"read", "w"/"write", or "a"/"append".', &
        stat, errmsg)
      return
    end select

    call self%reset_state()

    if (target_mode == WPSIM_MODE_READ) then
      if (present(files)) then
        total = int(size(files), ip)
        if (total <= 0_ip) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'files(:) must contain at least one path.', stat, errmsg)
          return
        end if
        allocate(self%files(total))
        do i = 1_ip, total
          if (len_trim(files(i)) == 0 .or. len_trim(files(i)) > MAX_FILENAME_LEN) then
            call self%reset_state()
            call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
              'Each path in files(:) must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
            return
          end if
          self%files(i) = trim(files(i))
        end do
        self%nfiles = total
      else
        if (.not. present(dir) .or. .not. present(dates)) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'Read mode requires either files(:) or both dir and dates(:).', stat, errmsg)
          return
        end if
        ndates = int(size(dates), ip)
        if (ndates <= 0_ip) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'dates(:) must contain at least one date string.', stat, errmsg)
          return
        end if

        if (present(prefixes)) then
          npref = int(size(prefixes), ip)
          if (npref <= 0_ip) then
            call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
              'prefixes(:) must be non-empty.', stat, errmsg)
            return
          end if
        else
          npref = 1_ip
        end if

        total = ndates * npref
        allocate(self%files(total))
        k = 0_ip
        do i = 1_ip, ndates
          do j = 1_ip, npref
            if (present(prefixes)) then
              call join_wps_path(dir, prefixes(j), dates(i), path_tmp, stat=lstat, errmsg=lerrmsg)
            else if (present(prefix)) then
              call join_wps_path(dir, prefix, dates(i), path_tmp, stat=lstat, errmsg=lerrmsg)
            else
              call join_wps_path(dir, 'FILE:', dates(i), path_tmp, stat=lstat, errmsg=lerrmsg)
            end if
            if (lstat /= WPSIM_OK) then
              call self%reset_state()
              call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
              return
            end if
            k = k + 1_ip
            self%files(k) = path_tmp
          end do
        end do
        self%nfiles = total
      end if

      ! Verify all input files exist up front (without keeping all FDs open)
      do i = 1_ip, self%nfiles
        inquire(file=trim(self%files(i)), exist=exist)
        if (.not. exist) then
          path_tmp = self%files(i)
          call self%reset_state()
          call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
            'Dataset file does not exist: ' // trim(path_tmp), stat, errmsg)
          return
        end if
      end do

      self%stream_file_idx = 1_ip
      self%stream_pos      = 1_i64
    else
      ! Write / append mode: route outputs to dir/prefix<date> by field hdate
      if (.not. present(dir)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Write/append mode requires dir.', stat, errmsg)
        return
      end if
      if (len_trim(dir) == 0 .or. len_trim(dir) > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Output directory path must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      self%out_dir = trim(dir)

      if (present(prefix)) then
        if (len_trim(prefix) > MAX_FILENAME_LEN) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'Prefix exceeds MAX_FILENAME_LEN.', stat, errmsg)
          return
        end if
        self%out_prefix = trim(prefix)
      else
        self%out_prefix = 'FILE:'
      end if

      if (present(date_len)) then
        if (date_len /= 13_ip .and. date_len /= 16_ip .and. date_len /= 19_ip) then
          call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
            'date_len must be 13 (YYYY-MM-DD_HH), 16 (YYYY-MM-DD_HH:MM), or 19 (YYYY-MM-DD_HH:MM:SS).', &
            stat, errmsg)
          return
        end if
        self%date_len = date_len
      else
        self%date_len = 13_ip
      end if
    end if

    self%is_open   = .true.
    self%mode      = target_mode
    self%is_append = is_append
  end subroutine open_dataset

  subroutine close_dataset(self, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip)        :: lstat
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    lstat = WPSIM_OK
    lerrmsg = ''
    if (self%active_file%is_opened()) then
      call self%active_file%close(stat=lstat, errmsg=lerrmsg)
    end if

    call self%reset_state()

    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
    end if
  end subroutine close_dataset

  subroutine dataset_reset_state(self)
    class(wpsim_dataset), intent(inout) :: self
    integer(ip) :: lstat

    if (self%active_file%is_opened()) then
      call self%active_file%close(stat=lstat)
    end if
    if (allocated(self%files)) deallocate(self%files)
    if (allocated(self%written_files)) deallocate(self%written_files)
    if (allocated(self%entries)) deallocate(self%entries)

    self%is_open           = .false.
    self%mode              = WPSIM_MODE_CLOSED
    self%is_append         = .false.
    self%nfiles            = 0_ip
    self%out_dir           = ''
    self%out_prefix        = 'FILE:'
    self%date_len          = 13_ip
    self%nwritten          = 0_ip
    self%active_file_idx   = 0_ip
    self%active_write_path = ''
    self%stream_file_idx   = 0_ip
    self%stream_pos        = 1_i64
    self%indexed           = .false.
    self%nentries          = 0_ip
  end subroutine dataset_reset_state

  subroutine finalize_dataset(self)
    type(wpsim_dataset), intent(inout) :: self
    call self%reset_state()
  end subroutine finalize_dataset

  pure function dataset_is_opened(self) result(opened)
    class(wpsim_dataset), intent(in) :: self
    logical                          :: opened
    opened = self%is_open
  end function dataset_is_opened

  pure function dataset_num_files(self) result(n)
    class(wpsim_dataset), intent(in) :: self
    integer(ip)                      :: n
    n = self%nfiles
  end function dataset_num_files

  pure function dataset_num_written_files(self) result(n)
    class(wpsim_dataset), intent(in) :: self
    integer(ip)                      :: n
    n = self%nwritten
  end function dataset_num_written_files

  subroutine dataset_get_written_files(self, paths, stat, errmsg)
    class(wpsim_dataset),                         intent(in)            :: self
    character(len=MAX_FILENAME_LEN), allocatable, intent(out)           :: paths(:)
    integer(ip),                                  intent(out), optional :: stat
    character(len=*),                             intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    allocate(paths(self%nwritten))
    if (self%nwritten > 0_ip) then
      paths(1:self%nwritten) = self%written_files(1:self%nwritten)
    end if
  end subroutine dataset_get_written_files

  !---------------------------------------------------------------------
  ! Active file switching & cross-file streaming
  !---------------------------------------------------------------------

  subroutine dataset_ensure_read_file(self, file_idx, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(in)            :: file_idx
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip)        :: lstat
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (file_idx < 1_ip .or. file_idx > self%nfiles) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Dataset file index out of bounds.', stat, errmsg)
      return
    end if

    if (self%active_file_idx == file_idx .and. self%active_file%is_opened()) then
      return
    end if

    if (self%active_file%is_opened()) then
      call self%active_file%close(stat=lstat, errmsg=lerrmsg)
      self%active_file_idx = 0_ip
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end if

    call self%active_file%open(file=trim(self%files(file_idx)), mode='r', stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      self%active_file_idx = 0_ip
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    self%active_file_idx = file_idx
  end subroutine dataset_ensure_read_file

  subroutine rewind_dataset(self, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot rewind dataset: not open in read mode.', stat, errmsg)
      return
    end if

    self%stream_file_idx = 1_ip
    self%stream_pos      = 1_i64
  end subroutine rewind_dataset

  subroutine dataset_read_next(self, record, eof, stat, errmsg, read_slab)
    class(wpsim_dataset), intent(inout)         :: self
    type(wpsim_record),   intent(out)           :: record
    logical,              intent(out), optional :: eof
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg
    logical,              intent(in),  optional :: read_slab

    integer(ip)        :: lstat
    integer(i64)       :: cur_pos, next_pos
    logical            :: local_eof
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (present(eof)) eof = .false.

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_next: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    do
      if (self%stream_file_idx < 1_ip .or. self%stream_file_idx > self%nfiles) then
        if (present(eof)) then
          eof = .true.
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of dataset reached.', stat, errmsg)
        end if
        return
      end if

      call self%ensure_read_file(self%stream_file_idx, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      call self%active_file%tell(cur_pos, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      if (cur_pos == self%stream_pos) then
        call self%active_file%read_next(record, eof=local_eof, stat=lstat, &
                                        errmsg=lerrmsg, read_slab=read_slab)
      else
        ! Active file was repositioned (e.g. by random get_record); resume at stream_pos
        call self%active_file%read_at(self%stream_pos, record, stat=lstat, &
                                      errmsg=lerrmsg, read_slab=read_slab)
        local_eof = (lstat == WPSIM_EOF)
        if (local_eof) lstat = WPSIM_OK
      end if

      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, &
          'Error in file "' // trim(self%files(self%stream_file_idx)) // '": ' // trim(lerrmsg), &
          stat, errmsg)
        return
      end if

      if (local_eof) then
        self%stream_file_idx = self%stream_file_idx + 1_ip
        self%stream_pos      = 1_i64
        cycle
      end if

      call self%active_file%tell(next_pos, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
      self%stream_pos = next_pos
      return
    end do
  end subroutine dataset_read_next

  !---------------------------------------------------------------------
  ! Lazy byte-offset indexing & indexed access
  !---------------------------------------------------------------------

  subroutine index_dataset(self, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip), parameter :: INITIAL_CAP = 128_ip
    integer(ip)            :: fi, cap, count, lstat
    integer(i64)           :: pos_before
    logical                :: local_eof
    type(wpsim_record)     :: rec
    type(wpsim_proj)       :: proj
    character(len=256)     :: lerrmsg
    type(wpsim_index_entry), allocatable :: buf(:), grown(:)

    call wpsim_set_ok(stat, errmsg)

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot index dataset: not open in read mode.', stat, errmsg)
      return
    end if

    if (allocated(self%entries)) deallocate(self%entries)
    self%nentries = 0_ip
    self%indexed  = .false.

    cap   = INITIAL_CAP
    count = 0_ip
    allocate(buf(cap))

    do fi = 1_ip, self%nfiles
      call self%ensure_read_file(fi, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
      call self%active_file%rewind(stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      do
        call self%active_file%tell(pos_before, stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if

        call self%active_file%read_next(rec, eof=local_eof, stat=lstat, &
                                        errmsg=lerrmsg, read_slab=.false.)
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, &
            'Failed indexing file "' // trim(self%files(fi)) // '": ' // trim(lerrmsg), &
            stat, errmsg)
          return
        end if
        if (local_eof) exit

        if (count == cap) then
          allocate(grown(cap * 2_ip))
          grown(1:count) = buf(1:count)
          call move_alloc(grown, buf)
          cap = cap * 2_ip
        end if

        count = count + 1_ip
        proj = rec%get_proj()
        buf(count)%file_idx    = fi
        buf(count)%byte_offset = pos_before
        buf(count)%hdate       = rec%get_hdate()
        buf(count)%field       = rec%get_name()
        buf(count)%units       = rec%get_units()
        buf(count)%map_source  = rec%get_map_source()
        buf(count)%desc        = rec%get_desc()
        buf(count)%xlvl        = rec%get_xlvl()
        buf(count)%xfcst       = rec%get_xfcst()
        buf(count)%nx          = rec%get_nx()
        buf(count)%ny          = rec%get_ny()
        buf(count)%iproj       = proj%iproj
      end do
    end do

    self%nentries = count
    if (count > 0_ip) then
      call move_alloc(buf, self%entries)
    else
      deallocate(buf)
    end if
    self%indexed = .true.
  end subroutine index_dataset

  subroutine dataset_ensure_indexed(self, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%indexed) then
      call self%index(stat=stat, errmsg=errmsg)
    end if
  end subroutine dataset_ensure_indexed

  pure function dataset_num_records(self) result(n)
    class(wpsim_dataset), intent(in) :: self
    integer(ip)                      :: n
    n = self%nentries
  end function dataset_num_records

  subroutine dataset_get_index_entry(self, idx, entry, stat, errmsg)
    class(wpsim_dataset),    intent(in)            :: self
    integer(ip),             intent(in)            :: idx
    type(wpsim_index_entry), intent(out)           :: entry
    integer(ip),             intent(out), optional :: stat
    character(len=*),        intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%indexed .or. idx < 1_ip .or. idx > self%nentries .or. .not. allocated(self%entries)) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Index entry out of bounds (call index() first and check num_records()).', stat, errmsg)
      return
    end if
    entry = self%entries(idx)
  end subroutine dataset_get_index_entry

  subroutine dataset_find_records(self, field, indices, hdate, xlvl, tol, stat, errmsg)
    class(wpsim_dataset),     intent(inout)         :: self
    character(len=*),         intent(in)            :: field
    integer(ip), allocatable, intent(out)           :: indices(:)
    character(len=*),         intent(in),  optional :: hdate
    real(wp),                 intent(in),  optional :: xlvl
    real(wp),                 intent(in),  optional :: tol
    integer(ip),              intent(out), optional :: stat
    character(len=*),         intent(out), optional :: errmsg

    real(wp)           :: level_tol
    character(len=24)  :: norm_date
    integer(ip)        :: i, matches, k, lstat
    logical            :: matched
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot find_records: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    call self%ensure_indexed(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    level_tol = DEFAULT_LEVEL_TOL
    if (present(tol)) level_tol = tol

    norm_date = ''
    if (present(hdate)) then
      call wpsim_normalize_hdate(hdate, norm_date, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end if

    if (self%nentries == 0_ip .or. .not. allocated(self%entries)) then
      allocate(indices(0))
      return
    end if

    matches = 0_ip
    do i = 1_ip, self%nentries
      matched = (trim(self%entries(i)%field) == trim(field))
      if (matched .and. present(hdate)) then
        matched = (trim(self%entries(i)%hdate) == trim(norm_date))
      end if
      if (matched .and. present(xlvl)) then
        matched = (abs(self%entries(i)%xlvl - xlvl) <= level_tol)
      end if
      if (matched) matches = matches + 1_ip
    end do

    allocate(indices(matches))
    k = 0_ip
    do i = 1_ip, self%nentries
      matched = (trim(self%entries(i)%field) == trim(field))
      if (matched .and. present(hdate)) then
        matched = (trim(self%entries(i)%hdate) == trim(norm_date))
      end if
      if (matched .and. present(xlvl)) then
        matched = (abs(self%entries(i)%xlvl - xlvl) <= level_tol)
      end if
      if (matched) then
        k = k + 1_ip
        indices(k) = i
      end if
    end do
  end subroutine dataset_find_records

  subroutine dataset_get_record(self, idx, record, stat, errmsg, read_slab)
    class(wpsim_dataset), intent(inout)         :: self
    integer(ip),          intent(in)            :: idx
    type(wpsim_record),   intent(out)           :: record
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg
    logical,              intent(in),  optional :: read_slab

    integer(ip)        :: lstat, fi
    integer(i64)       :: offset
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot get_record: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    call self%ensure_indexed(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (idx < 1_ip .or. idx > self%nentries .or. .not. allocated(self%entries)) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Dataset record index out of bounds.', stat, errmsg)
      return
    end if

    fi     = self%entries(idx)%file_idx
    offset = self%entries(idx)%byte_offset

    call self%ensure_read_file(fi, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    call self%active_file%read_at(offset, record, stat=lstat, errmsg=lerrmsg, read_slab=read_slab)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, &
        'Failed reading record from "' // trim(self%files(fi)) // '": ' // trim(lerrmsg), &
        stat, errmsg)
    end if
  end subroutine dataset_get_record

  !---------------------------------------------------------------------
  ! High-level 3-D / 4-D array assembly
  !---------------------------------------------------------------------

  subroutine collect_unique_hdates(self, field, hdates, nt, xlvl, level_tol)
    class(wpsim_dataset),           intent(in)  :: self
    character(len=*),               intent(in)  :: field
    character(len=24), allocatable, intent(out) :: hdates(:)
    integer(ip),                    intent(out) :: nt
    real(wp),                       intent(in), optional :: xlvl
    real(wp),                       intent(in)  :: level_tol

    integer(ip) :: i, j
    logical     :: matched, exists
    character(len=24), allocatable :: tmp(:)

    nt = 0_ip
    if (self%nentries == 0_ip .or. .not. allocated(self%entries)) then
      allocate(hdates(0))
      return
    end if

    allocate(tmp(self%nentries))
    do i = 1_ip, self%nentries
      matched = (trim(self%entries(i)%field) == trim(field))
      if (matched .and. present(xlvl)) then
        matched = (abs(self%entries(i)%xlvl - xlvl) <= level_tol)
      end if
      if (.not. matched) cycle

      exists = .false.
      do j = 1_ip, nt
        if (trim(tmp(j)) == trim(self%entries(i)%hdate)) then
          exists = .true.
          exit
        end if
      end do
      if (.not. exists) then
        nt = nt + 1_ip
        tmp(nt) = self%entries(i)%hdate
      end if
    end do

    allocate(hdates(nt))
    if (nt > 0_ip) then
      hdates(1:nt) = tmp(1:nt)
      call sort_hdates_asc(hdates, nt)
    end if
  end subroutine collect_unique_hdates

  subroutine collect_unique_levels(self, field, norm_date, include_special, level_tol, levels, nz)
    class(wpsim_dataset),  intent(in)  :: self
    character(len=*),      intent(in)  :: field
    character(len=24),     intent(in)  :: norm_date
    logical,               intent(in)  :: include_special
    real(wp),              intent(in)  :: level_tol
    real(wp), allocatable, intent(out) :: levels(:)
    integer(ip),           intent(out) :: nz

    integer(ip) :: i, j
    logical     :: exists
    real(wp), allocatable :: tmp(:)

    nz = 0_ip
    if (self%nentries == 0_ip .or. .not. allocated(self%entries)) then
      allocate(levels(0))
      return
    end if

    allocate(tmp(self%nentries))
    do i = 1_ip, self%nentries
      if (trim(self%entries(i)%field) /= trim(field)) cycle
      if (trim(self%entries(i)%hdate) /= trim(norm_date)) cycle
      if (.not. include_special .and. self%entries(i)%xlvl >= SPECIAL_LEVEL_MIN) cycle

      exists = .false.
      do j = 1_ip, nz
        if (abs(tmp(j) - self%entries(i)%xlvl) <= level_tol) then
          exists = .true.
          exit
        end if
      end do
      if (.not. exists) then
        nz = nz + 1_ip
        tmp(nz) = self%entries(i)%xlvl
      end if
    end do

    allocate(levels(nz))
    if (nz > 0_ip) then
      levels(1:nz) = tmp(1:nz)
      call sort_levels_desc(levels, nz)
    end if
  end subroutine collect_unique_levels

  subroutine find_single_entry(self, field, norm_date, idx, xlvl, level_tol, stat, errmsg)
    class(wpsim_dataset), intent(in)            :: self
    character(len=*),     intent(in)            :: field
    character(len=24),    intent(in)            :: norm_date
    integer(ip),          intent(out)           :: idx
    real(wp),             intent(in),  optional :: xlvl
    real(wp),             intent(in)            :: level_tol
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    integer(ip) :: i, count
    logical     :: matched

    call wpsim_set_ok(stat, errmsg)
    idx   = 0_ip
    count = 0_ip

    do i = 1_ip, self%nentries
      matched = (trim(self%entries(i)%field) == trim(field) .and. &
                 trim(self%entries(i)%hdate) == trim(norm_date))
      if (matched .and. present(xlvl)) then
        matched = (abs(self%entries(i)%xlvl - xlvl) <= level_tol)
      end if
      if (matched) then
        count = count + 1_ip
        if (count == 1_ip) idx = i
      end if
    end do

    if (count == 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
        'Record not found for field "' // trim(field) // '" at hdate "' // trim(norm_date) // '".', &
        stat, errmsg)
    else if (count > 1_ip .and. .not. present(xlvl)) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Multiple levels found for "' // trim(field) // '" at "' // trim(norm_date) // &
        '"; specify xlvl or use read_field3d/read_field4d.', stat, errmsg)
    end if
  end subroutine find_single_entry

  subroutine dataset_read_field2d_series(self, field, data, hdates, xlvl, target_hdates, &
                                         tol, proj, stat, errmsg)
    class(wpsim_dataset),           intent(inout)         :: self
    character(len=*),               intent(in)            :: field
    real(wp),         allocatable,  intent(out)           :: data(:, :, :)
    character(len=24), allocatable, intent(out)           :: hdates(:)
    real(wp),                       intent(in),  optional :: xlvl
    character(len=*),               intent(in),  optional :: target_hdates(:)
    real(wp),                       intent(in),  optional :: tol
    type(wpsim_proj),               intent(out), optional :: proj
    integer(ip),                    intent(out), optional :: stat
    character(len=*),               intent(out), optional :: errmsg

    real(wp)                   :: level_tol
    integer(ip)                :: nt, t, idx, nx, ny, lstat
    type(wpsim_record), target :: rec
    real(wp), pointer          :: view(:, :)
    character(len=256)         :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_field2d_series: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    call self%ensure_indexed(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    level_tol = DEFAULT_LEVEL_TOL
    if (present(tol)) level_tol = tol

    if (present(target_hdates)) then
      nt = int(size(target_hdates), ip)
      if (nt <= 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'target_hdates(:) must be non-empty.', stat, errmsg)
        return
      end if
      allocate(hdates(nt))
      do t = 1_ip, nt
        call wpsim_normalize_hdate(target_hdates(t), hdates(t), stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
      end do
    else
      call collect_unique_hdates(self, field, hdates, nt, xlvl=xlvl, level_tol=level_tol)
      if (nt == 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'No matching records found for 2-D series field "' // trim(field) // '".', stat, errmsg)
        return
      end if
    end if

    nx = 0_ip
    ny = 0_ip
    do t = 1_ip, nt
      call find_single_entry(self, field, hdates(t), idx, xlvl=xlvl, level_tol=level_tol, &
                             stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      call self%get_record(idx, rec, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      if (t == 1_ip) then
        nx = rec%get_nx()
        ny = rec%get_ny()
        allocate(data(nx, ny, nt))
        if (present(proj)) proj = rec%get_proj()
      else if (rec%get_nx() /= nx .or. rec%get_ny() /= ny) then
        deallocate(data)
        call wpsim_handle_error(WPSIM_ERR_FORMAT, &
          'Inconsistent grid dimensions across time steps for field "' // trim(field) // '".', &
          stat, errmsg)
        return
      end if

      view => rec%slab_view()
      data(:, :, t) = view
    end do
  end subroutine dataset_read_field2d_series

  subroutine dataset_read_field3d(self, field, data, levels, hdate, target_levels, &
                                  include_special_levels, tol, proj, stat, errmsg)
    class(wpsim_dataset),  intent(inout)         :: self
    character(len=*),      intent(in)            :: field
    real(wp), allocatable, intent(out)           :: data(:, :, :)
    real(wp), allocatable, intent(out)           :: levels(:)
    character(len=*),      intent(in),  optional :: hdate
    real(wp),              intent(in),  optional :: target_levels(:)
    logical,               intent(in),  optional :: include_special_levels
    real(wp),              intent(in),  optional :: tol
    type(wpsim_proj),      intent(out), optional :: proj
    integer(ip),           intent(out), optional :: stat
    character(len=*),      intent(out), optional :: errmsg

    real(wp)                   :: level_tol
    logical                    :: include_special
    character(len=24)          :: norm_date
    character(len=24), allocatable :: avail_dates(:)
    integer(ip)                :: nt, nz, k, idx, nx, ny, lstat
    type(wpsim_record), target :: rec
    real(wp), pointer          :: view(:, :)
    character(len=256)         :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_field3d: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    call self%ensure_indexed(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    level_tol = DEFAULT_LEVEL_TOL
    if (present(tol)) level_tol = tol

    include_special = .false.
    if (present(include_special_levels)) include_special = include_special_levels

    if (present(hdate)) then
      call wpsim_normalize_hdate(hdate, norm_date, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    else
      call collect_unique_hdates(self, field, avail_dates, nt, level_tol=level_tol)
      if (nt == 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'No matching records found for 3-D field "' // trim(field) // '".', stat, errmsg)
        return
      else if (nt > 1_ip) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Dataset contains multiple hdates for "' // trim(field) // &
          '"; specify hdate or use read_field4d.', stat, errmsg)
        return
      end if
      norm_date = avail_dates(1)
    end if

    if (present(target_levels)) then
      nz = int(size(target_levels), ip)
      if (nz <= 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'target_levels(:) must be non-empty.', stat, errmsg)
        return
      end if
      allocate(levels(nz))
      levels = target_levels
    else
      call collect_unique_levels(self, field, norm_date, include_special, level_tol, levels, nz)
      if (nz == 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'No matching vertical levels found for 3-D field "' // trim(field) // &
          '" at "' // trim(norm_date) // '".', stat, errmsg)
        return
      end if
    end if

    nx = 0_ip
    ny = 0_ip
    do k = 1_ip, nz
      call find_single_entry(self, field, norm_date, idx, xlvl=levels(k), level_tol=level_tol, &
                             stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      call self%get_record(idx, rec, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      if (k == 1_ip) then
        nx = rec%get_nx()
        ny = rec%get_ny()
        allocate(data(nx, ny, nz))
        if (present(proj)) proj = rec%get_proj()
      else if (rec%get_nx() /= nx .or. rec%get_ny() /= ny) then
        deallocate(data)
        call wpsim_handle_error(WPSIM_ERR_FORMAT, &
          'Inconsistent grid dimensions across levels for field "' // trim(field) // '".', &
          stat, errmsg)
        return
      end if

      view => rec%slab_view()
      data(:, :, k) = view
    end do
  end subroutine dataset_read_field3d

  subroutine dataset_read_field4d(self, field, data, levels, hdates, target_levels, &
                                  target_hdates, include_special_levels, tol, proj, stat, errmsg)
    class(wpsim_dataset),           intent(inout)         :: self
    character(len=*),               intent(in)            :: field
    real(wp),         allocatable,  intent(out)           :: data(:, :, :, :)
    real(wp),         allocatable,  intent(out)           :: levels(:)
    character(len=24), allocatable, intent(out)           :: hdates(:)
    real(wp),                       intent(in),  optional :: target_levels(:)
    character(len=*),               intent(in),  optional :: target_hdates(:)
    logical,                        intent(in),  optional :: include_special_levels
    real(wp),                       intent(in),  optional :: tol
    type(wpsim_proj),               intent(out), optional :: proj
    integer(ip),                    intent(out), optional :: stat
    character(len=*),               intent(out), optional :: errmsg

    real(wp)                   :: level_tol
    logical                    :: include_special
    integer(ip)                :: nt, nz, t, k, idx, nx, ny, lstat
    type(wpsim_record), target :: rec
    real(wp), pointer          :: view(:, :)
    character(len=256)         :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_field4d: dataset is not open in read mode.', stat, errmsg)
      return
    end if

    call self%ensure_indexed(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    level_tol = DEFAULT_LEVEL_TOL
    if (present(tol)) level_tol = tol

    include_special = .false.
    if (present(include_special_levels)) include_special = include_special_levels

    if (present(target_hdates)) then
      nt = int(size(target_hdates), ip)
      if (nt <= 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'target_hdates(:) must be non-empty.', stat, errmsg)
        return
      end if
      allocate(hdates(nt))
      do t = 1_ip, nt
        call wpsim_normalize_hdate(target_hdates(t), hdates(t), stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
      end do
    else
      call collect_unique_hdates(self, field, hdates, nt, level_tol=level_tol)
      if (nt == 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'No matching records found for 4-D field "' // trim(field) // '".', stat, errmsg)
        return
      end if
    end if

    if (present(target_levels)) then
      nz = int(size(target_levels), ip)
      if (nz <= 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'target_levels(:) must be non-empty.', stat, errmsg)
        return
      end if
      allocate(levels(nz))
      levels = target_levels
    else
      call collect_unique_levels(self, field, hdates(1), include_special, level_tol, levels, nz)
      if (nz == 0_ip) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'No matching vertical levels found for 4-D field "' // trim(field) // &
          '" at "' // trim(hdates(1)) // '".', stat, errmsg)
        return
      end if
    end if

    nx = 0_ip
    ny = 0_ip
    ! Iterate time outermost so all levels at one valid time reuse the same open file
    do t = 1_ip, nt
      do k = 1_ip, nz
        call find_single_entry(self, field, hdates(t), idx, xlvl=levels(k), level_tol=level_tol, &
                               stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          if (allocated(data)) deallocate(data)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if

        call self%get_record(idx, rec, stat=lstat, errmsg=lerrmsg)
        if (lstat /= WPSIM_OK) then
          if (allocated(data)) deallocate(data)
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if

        if (t == 1_ip .and. k == 1_ip) then
          nx = rec%get_nx()
          ny = rec%get_ny()
          allocate(data(nx, ny, nz, nt))
          if (present(proj)) proj = rec%get_proj()
        else if (rec%get_nx() /= nx .or. rec%get_ny() /= ny) then
          deallocate(data)
          call wpsim_handle_error(WPSIM_ERR_FORMAT, &
            'Inconsistent grid dimensions in 4-D field "' // trim(field) // '".', stat, errmsg)
          return
        end if

        view => rec%slab_view()
        data(:, :, k, t) = view
      end do
    end do
  end subroutine dataset_read_field4d

  !---------------------------------------------------------------------
  ! Multi-file routed write (automatically switches FILE:<date> by hdate)
  !---------------------------------------------------------------------

  subroutine dataset_write(self, proj, field, stat, errmsg)
    class(wpsim_dataset), intent(inout)         :: self
    type(wpsim_proj),     intent(in)            :: proj
    class(wpsim_field),   intent(in)            :: field
    integer(ip),          intent(out), optional :: stat
    character(len=*),     intent(out), optional :: errmsg

    character(len=:), allocatable   :: hdate_str
    integer                         :: dlen
    character(len=MAX_FILENAME_LEN) :: target_path
    character(len=1)                :: open_mode
    integer(ip)                     :: lstat
    character(len=256)              :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_WRITE) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot write: dataset is not open in write/append mode.', stat, errmsg)
      return
    end if

    hdate_str = field%get_hdate()
    if (len_trim(hdate_str) == 0) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Cannot route field with empty hdate in wpsim_dataset%write().', stat, errmsg)
      return
    end if

    dlen = min(int(self%date_len), len_trim(hdate_str))
    call join_wps_path(self%out_dir, self%out_prefix, hdate_str(1:dlen), target_path, &
                       stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (.not. self%active_file%is_opened() .or. &
        trim(self%active_write_path) /= trim(target_path)) then
      if (self%active_file%is_opened()) then
        call self%active_file%close(stat=lstat, errmsg=lerrmsg)
        self%active_write_path = ''
        if (lstat /= WPSIM_OK) then
          call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
          return
        end if
      end if

      if (self%is_append .or. has_written_file(self, target_path)) then
        open_mode = 'a'
      else
        open_mode = 'w'
      end if

      call self%active_file%open(file=trim(target_path), mode=open_mode, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if

      self%active_write_path = trim(target_path)
      if (.not. has_written_file(self, target_path)) then
        call append_written_file(self, target_path)
      end if
    end if

    call self%active_file%write(proj, field, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, &
        'Failed writing to "' // trim(target_path) // '": ' // trim(lerrmsg), stat, errmsg)
    end if
  end subroutine dataset_write

end module wpsim_dataset_mod
