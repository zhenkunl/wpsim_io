module wpsim_stream_io
!-----------------------------------------------------------------------
! Standard Fortran stream I/O layer for big-endian WPS v5 sequential
! unformatted records (4-byte big-endian record markers).
!-----------------------------------------------------------------------
  use iso_fortran_env, only: iostat_end
  use wpsim_constants, only: i8, ip, i64, wp, WPSIM_OK, WPSIM_EOF, &
                             WPSIM_ERR_IO, WPSIM_ERR_FORMAT,       &
                             wpsim_set_ok, wpsim_handle_error
  implicit none
  private

  public :: stream_read_rec_begin
  public :: stream_read_rec_end
  public :: stream_write_rec_begin
  public :: stream_write_rec_end
  public :: stream_read_int32
  public :: stream_write_int32
  public :: stream_read_real32
  public :: stream_write_real32
  public :: stream_read_logical
  public :: stream_write_logical
  public :: stream_read_chars
  public :: stream_write_chars
  public :: stream_read_slab
  public :: stream_skip_slab_and_end
  public :: stream_write_slab

contains

  pure logical function host_is_little_endian()
    integer(i8) :: bytes(4)
    bytes = transfer(1_ip, bytes)
    host_is_little_endian = (bytes(1) == 1_i8)
  end function host_is_little_endian

  pure subroutine encode_int32_be(val, bytes)
    integer(ip), intent(in)  :: val
    integer(i8), intent(out) :: bytes(4)
    integer(i8)              :: tmp(4)

    tmp = transfer(val, tmp)
    if (host_is_little_endian()) then
      bytes = tmp(4:1:-1)
    else
      bytes = tmp
    end if
  end subroutine encode_int32_be

  pure function decode_int32_be(bytes) result(val)
    integer(i8), intent(in) :: bytes(4)
    integer(ip)             :: val
    integer(i8)             :: tmp(4)

    if (host_is_little_endian()) then
      tmp = bytes(4:1:-1)
    else
      tmp = bytes
    end if
    val = transfer(tmp, val)
  end function decode_int32_be

  pure subroutine encode_real32_be(val, bytes)
    real(wp),    intent(in)  :: val
    integer(i8), intent(out) :: bytes(4)
    integer(i8)              :: tmp(4)

    tmp = transfer(val, tmp)
    if (host_is_little_endian()) then
      bytes = tmp(4:1:-1)
    else
      bytes = tmp
    end if
  end subroutine encode_real32_be

  pure function decode_real32_be(bytes) result(val)
    integer(i8), intent(in) :: bytes(4)
    real(wp)                :: val
    integer(i8)             :: tmp(4)

    if (host_is_little_endian()) then
      tmp = bytes(4:1:-1)
    else
      tmp = bytes
    end if
    val = transfer(tmp, val)
  end function decode_real32_be

  subroutine stream_read_rec_begin(unit, expected_bytes, actual_bytes, allow_eof, eof, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: expected_bytes ! < 0 means caller validates length
    integer(i64),     intent(out)           :: actual_bytes
    logical,          intent(in)            :: allow_eof
    logical,          intent(out), optional :: eof
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8)  :: bytes(4)
    integer      :: ios
    integer(i64) :: pos_now, file_size
    integer(ip)  :: marker

    call wpsim_set_ok(stat, errmsg)
    actual_bytes = 0_i64
    if (present(eof)) eof = .false.

    inquire(unit=unit, pos=pos_now, size=file_size, iostat=ios)
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'Failed to query stream position/size.', stat, errmsg)
      return
    end if

    if (allow_eof .and. file_size >= 0_i64 .and. pos_now > file_size) then
      if (present(eof)) then
        eof = .true.
      else
        if (present(stat)) then
          stat = WPSIM_EOF
          if (present(errmsg)) errmsg = 'End of file reached.'
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
        end if
      end if
      return
    end if

    read(unit, iostat=ios) bytes
    if (ios == iostat_end) then
      if (allow_eof .and. file_size < 0_i64) then
        if (present(eof)) then
          eof = .true.
        else if (present(stat)) then
          stat = WPSIM_EOF
          if (present(errmsg)) errmsg = 'End of file reached.'
        end if
        return
      end if
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading record marker.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading record header marker.', stat, errmsg)
      return
    end if

    marker = decode_int32_be(bytes)
    if (marker < 0_ip) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Negative record length marker encountered.', stat, errmsg)
      return
    end if

    actual_bytes = int(marker, i64)
    if (expected_bytes >= 0_i64 .and. actual_bytes /= expected_bytes) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Record length marker does not match expected WPS v5 layout.', stat, errmsg)
      return
    end if
  end subroutine stream_read_rec_begin

  subroutine stream_read_rec_end(unit, expected_bytes, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: expected_bytes
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios
    integer(ip) :: marker

    call wpsim_set_ok(stat, errmsg)
    read(unit, iostat=ios) bytes
    if (ios == iostat_end) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading trailing record marker.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading trailing record marker.', stat, errmsg)
      return
    end if

    marker = decode_int32_be(bytes)
    if (int(marker, i64) /= expected_bytes) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Trailing record marker does not match leading record marker.', stat, errmsg)
      return
    end if
  end subroutine stream_read_rec_end

  subroutine stream_write_rec_begin(unit, nbytes, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: nbytes
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    if (nbytes < 0_i64 .or. nbytes > int(huge(0_ip), i64)) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Record size exceeds 4-byte sequential record marker limit.', stat, errmsg)
      return
    end if

    call encode_int32_be(int(nbytes, ip), bytes)
    write(unit, iostat=ios) bytes
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing leading record marker.', stat, errmsg)
    end if
  end subroutine stream_write_rec_begin

  subroutine stream_write_rec_end(unit, nbytes, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: nbytes
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    call encode_int32_be(int(nbytes, ip), bytes)
    write(unit, iostat=ios) bytes
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing trailing record marker.', stat, errmsg)
    end if
  end subroutine stream_write_rec_end

  subroutine stream_read_int32(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(ip),      intent(out)           :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    val = 0_ip
    read(unit, iostat=ios) bytes
    if (ios == iostat_end) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading 32-bit integer.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading 32-bit integer.', stat, errmsg)
      return
    end if
    val = decode_int32_be(bytes)
  end subroutine stream_read_int32

  subroutine stream_write_int32(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(ip),      intent(in)            :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    call encode_int32_be(val, bytes)
    write(unit, iostat=ios) bytes
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing 32-bit integer.', stat, errmsg)
    end if
  end subroutine stream_write_int32

  subroutine stream_read_real32(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    real(wp),         intent(out)           :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    val = 0.0_wp
    read(unit, iostat=ios) bytes
    if (ios == iostat_end) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading 32-bit real.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading 32-bit real.', stat, errmsg)
      return
    end if
    val = decode_real32_be(bytes)
  end subroutine stream_read_real32

  subroutine stream_write_real32(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    real(wp),         intent(in)            :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i8) :: bytes(4)
    integer     :: ios

    call wpsim_set_ok(stat, errmsg)
    call encode_real32_be(val, bytes)
    write(unit, iostat=ios) bytes
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing 32-bit real.', stat, errmsg)
    end if
  end subroutine stream_write_real32

  subroutine stream_read_logical(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    logical,          intent(out)           :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(ip)        :: ival
    integer(ip)        :: lstat
    character(len=256) :: lerrmsg

    val = .false.
    call stream_read_int32(unit, ival, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if
    ! Accept both gfortran (1) and ifort/nvfortran (-1) true encodings
    val = (ival /= 0_ip)
    call wpsim_set_ok(stat, errmsg)
  end subroutine stream_read_logical

  subroutine stream_write_logical(unit, val, stat, errmsg)
    integer,          intent(in)            :: unit
    logical,          intent(in)            :: val
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(ip) :: ival

    if (val) then
      ival = 1_ip
    else
      ival = 0_ip
    end if
    call stream_write_int32(unit, ival, stat=stat, errmsg=errmsg)
  end subroutine stream_write_logical

  subroutine stream_read_chars(unit, str, stat, errmsg)
    integer,          intent(in)            :: unit
    character(len=*), intent(out)           :: str
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    str = ''
    read(unit, iostat=ios) str
    if (ios == iostat_end) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading character field.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading character field.', stat, errmsg)
    end if
  end subroutine stream_read_chars

  subroutine stream_write_chars(unit, str, stat, errmsg)
    integer,          intent(in)            :: unit
    character(len=*), intent(in)            :: str
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    write(unit, iostat=ios) str
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing character field.', stat, errmsg)
    end if
  end subroutine stream_write_chars

  subroutine stream_read_slab(unit, slab, stat, errmsg)
    integer,          intent(in)            :: unit
    real(wp),         intent(out)           :: slab(:, :)
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer                  :: ios
    integer                  :: i, j, nx, ny
    integer(i8), allocatable :: col_bytes(:, :)

    call wpsim_set_ok(stat, errmsg)
    nx = size(slab, 1)
    ny = size(slab, 2)

    if (.not. host_is_little_endian()) then
      read(unit, iostat=ios) slab
      if (ios == iostat_end) then
        call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading slab data.', stat, errmsg)
      else if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading slab data.', stat, errmsg)
      end if
      return
    end if

    ! Column-wise 4-byte buffer avoids full-array duplication and avoids
    ! touching unswapped bit patterns as FP values (safe under -fpe0 / -Ktrap=fp).
    allocate(col_bytes(4, nx))
    do j = 1, ny
      read(unit, iostat=ios) col_bytes
      if (ios == iostat_end) then
        call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading slab data.', stat, errmsg)
        return
      else if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading slab data.', stat, errmsg)
        return
      end if
      do i = 1, nx
        slab(i, j) = transfer(col_bytes(4:1:-1, i), 0.0_wp)
      end do
    end do
  end subroutine stream_read_slab

  subroutine stream_skip_slab_and_end(unit, expected_bytes, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: expected_bytes
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer(i64) :: cur_pos, file_size, tail_pos
    integer(i8)  :: bytes(4)
    integer      :: ios
    integer(ip)  :: marker

    call wpsim_set_ok(stat, errmsg)
    inquire(unit=unit, pos=cur_pos, size=file_size, iostat=ios)
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'Failed to query stream position while skipping slab.', stat, errmsg)
      return
    end if

    tail_pos = cur_pos + expected_bytes
    if (file_size >= 0_i64 .and. tail_pos + 3_i64 > file_size) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while skipping slab data.', stat, errmsg)
      return
    end if

    read(unit, pos=tail_pos, iostat=ios) bytes
    if (ios == iostat_end) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading trailing slab marker.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading trailing slab marker.', stat, errmsg)
      return
    end if

    marker = decode_int32_be(bytes)
    if (int(marker, i64) /= expected_bytes) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Trailing slab marker does not match leading slab marker.', stat, errmsg)
    end if
  end subroutine stream_skip_slab_and_end

  subroutine stream_write_slab(unit, slab, stat, errmsg)
    integer,          intent(in)            :: unit
    real(wp),         intent(in)            :: slab(:, :)
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer                  :: ios
    integer                  :: i, j, nx, ny
    integer(i8), allocatable :: col_bytes(:, :)
    integer(i8)              :: tmp(4)

    call wpsim_set_ok(stat, errmsg)
    nx = size(slab, 1)
    ny = size(slab, 2)

    if (.not. host_is_little_endian()) then
      write(unit, iostat=ios) slab
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing slab data.', stat, errmsg)
      end if
      return
    end if

    allocate(col_bytes(4, nx))
    do j = 1, ny
      do i = 1, nx
        tmp = transfer(slab(i, j), tmp)
        col_bytes(:, i) = tmp(4:1:-1)
      end do
      write(unit, iostat=ios) col_bytes
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing slab data.', stat, errmsg)
        return
      end if
    end do
  end subroutine stream_write_slab

end module wpsim_stream_io
