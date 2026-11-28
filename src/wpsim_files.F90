module wpsim_files
!-----------------------------------------------------------------------
! WPS Intermediate Format v5 file lifecycle, streaming & indexed I/O
!-----------------------------------------------------------------------
  use wpsim_constants,  only: ip, i64, wp, MAX_FILENAME_LEN,                    &
                              WPSIM_MODE_CLOSED, WPSIM_MODE_READ,               &
                              WPSIM_MODE_WRITE,                                 &
                              WPSIM_OK, WPSIM_EOF, WPSIM_ERR_IO,                &
                              WPSIM_ERR_INVALID_ARG, WPSIM_ERR_STATE,           &
                              WPSIM_ERR_NOT_FOUND,                              &
                              wpsim_set_ok, wpsim_handle_error
  use wpsim_projection, only: wpsim_proj
  use wpsim_fields,     only: wpsim_field, wpsim_record, wpsim_write_field_to_unit
  implicit none
  private

  public :: wpsim_file

  type :: wpsim_file
    private
    character(len=24)               :: hdate    = ''
    character(len=MAX_FILENAME_LEN) :: dir      = ''
    character(len=MAX_FILENAME_LEN) :: filename = ''
    character(len=MAX_FILENAME_LEN) :: prefix   = 'FILE:'
    integer                         :: iunit    = -1
    integer(ip)                     :: mode     = WPSIM_MODE_CLOSED
    logical                         :: is_open  = .false.
    integer(ip)                     :: nrecords = 0_ip
    type(wpsim_record), allocatable :: records(:)
  contains
    procedure, public,  pass(self) :: open         => open_file
    procedure, public,  pass(self) :: close        => close_file
    procedure, public,  pass(self) :: rewind       => rewind_file
    procedure, public,  pass(self) :: tell         => tell_file
    procedure, public,  pass(self) :: read_next    => read_next_record
    procedure, public,  pass(self) :: read_at      => read_record_at
    procedure, public,  pass(self) :: read         => read_records
    procedure, public,  pass(self) :: num_records  => file_num_records
    procedure, public,  pass(self) :: get_record   => file_get_record
    procedure, public,  pass(self) :: find_records => file_find_records
    procedure, public,  pass(self) :: print        => print_records
    procedure, public,  pass(self) :: write        => write_records
    procedure, public,  pass(self) :: is_opened    => file_is_opened
    procedure, private, pass(self) :: release      => release_records
    final                          :: finalize_file
  end type wpsim_file

contains

  subroutine build_file_path(self, file, dir, date, prefix, stat, errmsg)
    class(wpsim_file), intent(inout)        :: self
    character(len=*),  intent(in), optional :: file
    character(len=*),  intent(in), optional :: dir
    character(len=*),  intent(in), optional :: date
    character(len=*),  intent(in), optional :: prefix
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer :: dir_len, date_len, pref_len, total_len

    call wpsim_set_ok(stat, errmsg)

    if (present(file)) then
      if (len_trim(file) == 0 .or. len_trim(file) > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Filename must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      self%filename = trim(file)
      self%dir      = ''
      self%hdate    = ''
      self%prefix   = ''
      return
    end if

    if (.not. present(dir) .or. .not. present(date)) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Either file or both dir and date must be provided.', stat, errmsg)
      return
    end if

    dir_len  = len_trim(dir)
    date_len = len_trim(date)
    if (dir_len == 0 .or. dir_len > MAX_FILENAME_LEN) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Directory path must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
      return
    end if
    if (date_len == 0 .or. date_len > 19) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Date string must be non-empty and at most 19 characters (YYYY-MM-DD_hh:mm:ss).', stat, errmsg)
      return
    end if

    ! Strip trailing '/' characters except for root '/'
    do while (dir_len > 1)
      if (dir(dir_len:dir_len) /= '/') exit
      dir_len = dir_len - 1
    end do

    self%dir   = dir(1:dir_len)
    self%hdate = date(1:date_len)
    if (present(prefix)) then
      self%prefix = trim(prefix)
    else
      self%prefix = 'FILE:'
    end if
    pref_len = len_trim(self%prefix)

    if (dir_len == 1 .and. self%dir(1:1) == '/') then
      total_len = 1 + pref_len + date_len
      if (total_len > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Constructed filename exceeds MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      self%filename = '/' // self%prefix(1:pref_len) // self%hdate(1:date_len)
    else
      total_len = dir_len + 1 + pref_len + date_len
      if (total_len > MAX_FILENAME_LEN) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Constructed filename exceeds MAX_FILENAME_LEN.', stat, errmsg)
        return
      end if
      self%filename = self%dir(1:dir_len) // '/' // self%prefix(1:pref_len) // self%hdate(1:date_len)
    end if
  end subroutine build_file_path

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

  subroutine open_file(self, file, dir, date, prefix, mode, stat, errmsg)
    class(wpsim_file), intent(inout)         :: self
    character(len=*),  intent(in),  optional :: file
    character(len=*),  intent(in),  optional :: dir
    character(len=*),  intent(in),  optional :: date
    character(len=*),  intent(in),  optional :: prefix
    character(len=*),  intent(in),  optional :: mode
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer            :: ios
    integer(ip)        :: lstat, target_mode
    logical            :: exist, is_append
    character(len=16)  :: mode_str
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (self%is_open) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'wpsim_file is already open; call close() before open().', stat, errmsg)
      return
    end if

    is_append = .false.
    if (present(mode)) then
      if (len_trim(adjustl(mode)) == 0 .or. len_trim(adjustl(mode)) > len(mode_str)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Invalid open mode "' // trim(mode) // '": expected "r"/"read", "w"/"write", or "a"/"append".', &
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
        'Invalid open mode "' // trim(mode_str) // '": expected "r"/"read", "w"/"write", or "a"/"append".', &
        stat, errmsg)
      return
    end select

    call build_file_path(self, file=file, dir=dir, date=date, prefix=prefix, &
                         stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    if (target_mode == WPSIM_MODE_READ) then
      inquire(file=trim(self%filename), exist=exist)
      if (.not. exist) then
        call wpsim_handle_error(WPSIM_ERR_NOT_FOUND, &
          'File does not exist: ' // trim(self%filename), stat, errmsg)
        return
      end if
    end if

    call self%release()

    if (target_mode == WPSIM_MODE_READ) then
      open(newunit=self%iunit, file=trim(self%filename), access='stream', &
           form='unformatted', action='read', status='old', iostat=ios)
    else if (is_append) then
      open(newunit=self%iunit, file=trim(self%filename), access='stream', &
           form='unformatted', action='write', status='unknown', position='append', iostat=ios)
    else
      open(newunit=self%iunit, file=trim(self%filename), access='stream', &
           form='unformatted', action='write', status='replace', iostat=ios)
    end if

    if (ios /= 0) then
      self%iunit   = -1
      self%is_open = .false.
      self%mode    = WPSIM_MODE_CLOSED
      call wpsim_handle_error(WPSIM_ERR_IO, &
        'Cannot open WPS intermediate file: ' // trim(self%filename), stat, errmsg)
      return
    end if

    self%is_open = .true.
    self%mode    = target_mode
  end subroutine open_file

  subroutine close_file(self, stat, errmsg)
    class(wpsim_file), intent(inout)         :: self
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    call self%release()

    if (.not. self%is_open) then
      self%iunit = -1
      self%mode  = WPSIM_MODE_CLOSED
      return
    end if

    close(unit=self%iunit, iostat=ios)
    self%iunit   = -1
    self%is_open = .false.
    self%mode    = WPSIM_MODE_CLOSED

    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, &
        'Failed to close WPS intermediate file: ' // trim(self%filename), stat, errmsg)
    end if
  end subroutine close_file

  subroutine rewind_file(self, stat, errmsg)
    class(wpsim_file), intent(inout)         :: self
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot rewind: file is not open in read mode.', stat, errmsg)
      return
    end if

    rewind(unit=self%iunit, iostat=ios)
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, &
        'Failed to rewind WPS intermediate file.', stat, errmsg)
    end if
  end subroutine rewind_file

  subroutine tell_file(self, pos, stat, errmsg)
    class(wpsim_file), intent(in)            :: self
    integer(i64),      intent(out)           :: pos
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    pos = -1_i64
    if (.not. self%is_open) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot tell position: file is not open.', stat, errmsg)
      return
    end if

    inquire(unit=self%iunit, pos=pos, iostat=ios)
    if (ios /= 0) then
      pos = -1_i64
      call wpsim_handle_error(WPSIM_ERR_IO, &
        'Failed to query current file byte position.', stat, errmsg)
    end if
  end subroutine tell_file

  subroutine read_next_record(self, record, eof, stat, errmsg, read_slab)
    class(wpsim_file),  intent(inout)         :: self
    type(wpsim_record), intent(out)           :: record
    logical,            intent(out), optional :: eof
    integer(ip),        intent(out), optional :: stat
    character(len=*),   intent(out), optional :: errmsg
    logical,            intent(in),  optional :: read_slab

    call wpsim_set_ok(stat, errmsg)
    if (present(eof)) eof = .false.

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_next: file is not open in read mode.', stat, errmsg)
      return
    end if

    call record%read(self%iunit, eof=eof, stat=stat, errmsg=errmsg, read_slab=read_slab)
  end subroutine read_next_record

  subroutine read_record_at(self, pos, record, stat, errmsg, read_slab)
    class(wpsim_file),  intent(inout)         :: self
    integer(i64),       intent(in)            :: pos
    type(wpsim_record), intent(out)           :: record
    integer(ip),        intent(out), optional :: stat
    character(len=*),   intent(out), optional :: errmsg
    logical,            intent(in),  optional :: read_slab

    call wpsim_set_ok(stat, errmsg)

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read_at: file is not open in read mode.', stat, errmsg)
      return
    end if

    if (pos < 1_i64) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Byte offset pos must be >= 1.', stat, errmsg)
      return
    end if

    call record%read(self%iunit, stat=stat, errmsg=errmsg, read_slab=read_slab, pos=pos)
  end subroutine read_record_at

  subroutine read_records(self, stat, errmsg, read_slab)
    class(wpsim_file), intent(inout)         :: self
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg
    logical,           intent(in),  optional :: read_slab

    integer(ip), parameter          :: INITIAL_CAP = 32_ip
    integer(ip)                     :: cap, count, lstat
    logical                         :: is_eof
    character(len=256)              :: lerrmsg
    type(wpsim_record), allocatable :: buf(:), grown(:)

    call wpsim_set_ok(stat, errmsg)

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_READ) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot read: file is not open in read mode.', stat, errmsg)
      return
    end if

    call self%release()
    call self%rewind(stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    cap   = INITIAL_CAP
    count = 0_ip
    allocate(buf(cap))

    do
      if (count == cap) then
        allocate(grown(cap * 2_ip))
        grown(1:count) = buf(1:count)
        call move_alloc(grown, buf)
        cap = cap * 2_ip
      end if

      call buf(count + 1_ip)%read(self%iunit, eof=is_eof, stat=lstat, &
                                  errmsg=lerrmsg, read_slab=read_slab)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
      if (is_eof) exit
      count = count + 1_ip
    end do

    self%nrecords = count
    if (count > 0_ip) then
      call move_alloc(buf, self%records)
    else
      deallocate(buf)
    end if
  end subroutine read_records

  pure function file_num_records(self) result(n)
    class(wpsim_file), intent(in) :: self
    integer(ip)                   :: n
    n = self%nrecords
  end function file_num_records

  pure function file_is_opened(self) result(opened)
    class(wpsim_file), intent(in) :: self
    logical                       :: opened
    opened = self%is_open
  end function file_is_opened

  subroutine file_get_record(self, idx, record, stat, errmsg)
    class(wpsim_file),  intent(in)            :: self
    integer(ip),        intent(in)            :: idx
    type(wpsim_record), intent(out)           :: record
    integer(ip),        intent(out), optional :: stat
    character(len=*),   intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (idx < 1_ip .or. idx > self%nrecords .or. .not. allocated(self%records)) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Record index out of bounds (call read() first and check num_records()).', stat, errmsg)
      return
    end if

    record = self%records(idx)
  end subroutine file_get_record

  subroutine file_find_records(self, field, indices, xlvl, tol, stat, errmsg)
    class(wpsim_file),       intent(in)            :: self
    character(len=*),        intent(in)            :: field
    integer(ip), allocatable, intent(out)          :: indices(:)
    real(wp),                intent(in),  optional :: xlvl
    real(wp),                intent(in),  optional :: tol
    integer(ip),             intent(out), optional :: stat
    character(len=*),        intent(out), optional :: errmsg

    real(wp)    :: level_tol
    integer(ip) :: i, matches, k
    logical     :: matched

    call wpsim_set_ok(stat, errmsg)
    level_tol = 1.0e-3_wp
    if (present(tol)) level_tol = tol

    if (self%nrecords == 0_ip .or. .not. allocated(self%records)) then
      allocate(indices(0))
      return
    end if

    matches = 0_ip
    do i = 1_ip, self%nrecords
      matched = (self%records(i)%get_name() == trim(field))
      if (matched .and. present(xlvl)) then
        matched = (abs(self%records(i)%get_xlvl() - xlvl) <= level_tol)
      end if
      if (matched) matches = matches + 1_ip
    end do

    allocate(indices(matches))
    k = 0_ip
    do i = 1_ip, self%nrecords
      matched = (self%records(i)%get_name() == trim(field))
      if (matched .and. present(xlvl)) then
        matched = (abs(self%records(i)%get_xlvl() - xlvl) <= level_tol)
      end if
      if (matched) then
        k = k + 1_ip
        indices(k) = i
      end if
    end do
  end subroutine file_find_records

  subroutine print_records(self, n, unit, stat, errmsg)
    class(wpsim_file), intent(in)            :: self
    integer(ip),       intent(in),  optional :: n
    integer,           intent(in),  optional :: unit
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer(ip)        :: i, limit, lstat
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)

    if (self%nrecords == 0_ip .or. .not. allocated(self%records)) then
      return
    end if

    if (present(n)) then
      limit = min(max(n, 0_ip), self%nrecords)
    else
      limit = self%nrecords
    end if

    do i = 1_ip, limit
      call self%records(i)%print(unit=unit, stat=lstat, errmsg=lerrmsg)
      if (lstat /= WPSIM_OK) then
        call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
        return
      end if
    end do
  end subroutine print_records

  subroutine write_records(self, proj, field, stat, errmsg)
    class(wpsim_file),  intent(in)            :: self
    type(wpsim_proj),   intent(in)            :: proj
    class(wpsim_field), intent(in)            :: field
    integer(ip),        intent(out), optional :: stat
    character(len=*),   intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)

    if (.not. self%is_open .or. self%mode /= WPSIM_MODE_WRITE) then
      call wpsim_handle_error(WPSIM_ERR_STATE, &
        'Cannot write: file is not open in write mode.', stat, errmsg)
      return
    end if

    call wpsim_write_field_to_unit(self%iunit, proj, field, stat=stat, errmsg=errmsg)
  end subroutine write_records

  subroutine release_records(self)
    class(wpsim_file), intent(inout) :: self

    if (allocated(self%records)) deallocate(self%records)
    self%nrecords = 0_ip
  end subroutine release_records

  subroutine finalize_file(self)
    type(wpsim_file), intent(inout) :: self
    integer                         :: ios

    if (allocated(self%records)) deallocate(self%records)
    self%nrecords = 0_ip

    if (self%is_open) then
      close(unit=self%iunit, iostat=ios)
      self%is_open = .false.
      self%iunit   = -1
      self%mode    = WPSIM_MODE_CLOSED
    end if
  end subroutine finalize_file

end module wpsim_files
