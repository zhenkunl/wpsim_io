module wpsim_stream_io
!-----------------------------------------------------------------------
! Standard Fortran stream I/O layer for big-endian WPS v5 sequential
! unformatted records (4-byte big-endian record markers).
!
! Performance notes:
! - Header records are packed/unpacked in small stack byte buffers so
!   each record (or all 4 header records on write) uses a single I/O call.
! - 2-D slabs are transferred in cache-friendly int32 column chunks using
!   standard Fortran 2008 ishft/iand/ior byte swaps (vectorized to
!   hardware bswap/rev32) without ever placing unswapped bytes into
!   floating-point registers (safe under -fpe0 / -Ktrap=fp).
!-----------------------------------------------------------------------
  use iso_fortran_env, only: iostat_end
  use wpsim_constants, only: i8, ip, i64, wp, WPSIM_OK, WPSIM_EOF, &
                             WPSIM_ERR_IO, WPSIM_ERR_FORMAT,       &
                             wpsim_set_ok, wpsim_handle_error
  implicit none
  private

  integer(ip), parameter :: BSWAP_MASK1 = int(z'0000FF00', ip)
  integer(ip), parameter :: BSWAP_MASK2 = int(z'00FF0000', ip)
  integer,     parameter :: SLAB_CHUNK_ELEMS = 262144 ! 1 MiB scratch chunk

  public :: stream_read_framed
  public :: stream_write_raw_bytes
  public :: stream_read_rec_begin
  public :: stream_read_rec_end
  public :: stream_write_rec_begin
  public :: stream_write_rec_end
  public :: stream_read_slab
  public :: stream_skip_slab_and_end
  public :: stream_write_slab

  public :: pack_int32_be
  public :: unpack_int32_be
  public :: pack_real32_be
  public :: unpack_real32_be
  public :: pack_logical_be
  public :: unpack_logical_be
  public :: pack_chars
  public :: unpack_chars
  public :: pack_framed_record

contains

  pure logical function host_is_little_endian()
    integer(i8) :: bytes(4)
    bytes = transfer(1_ip, bytes)
    host_is_little_endian = (bytes(1) == 1_i8)
  end function host_is_little_endian

  pure function bswap_int32(v) result(res)
    integer(ip), intent(in) :: v
    integer(ip)             :: res
    res = ior(ior(ishft(v, 24), ishft(iand(v, BSWAP_MASK1), 8)), &
              ior(ishft(iand(v, BSWAP_MASK2), -8), ishft(v, -24)))
  end function bswap_int32

  pure subroutine encode_int32_be(val, bytes)
    integer(ip), intent(in)  :: val
    integer(i8), intent(out) :: bytes(4)
    integer(ip)              :: v

    if (host_is_little_endian()) then
      v = bswap_int32(val)
    else
      v = val
    end if
    bytes = transfer(v, bytes)
  end subroutine encode_int32_be

  pure function decode_int32_be(bytes) result(val)
    integer(i8), intent(in) :: bytes(4)
    integer(ip)             :: val
    integer(ip)             :: v

    v = transfer(bytes, v)
    if (host_is_little_endian()) then
      val = bswap_int32(v)
    else
      val = v
    end if
  end function decode_int32_be

  !---------------------------------------------------------------------
  ! Pure buffer pack / unpack helpers (zero I/O calls)
  !---------------------------------------------------------------------

  pure subroutine pack_int32_be(buf, pos, val)
    integer(i8), intent(inout) :: buf(:)
    integer,     intent(inout) :: pos
    integer(ip), intent(in)    :: val
    integer(i8)                :: bytes(4)

    call encode_int32_be(val, bytes)
    buf(pos:pos + 3) = bytes
    pos = pos + 4
  end subroutine pack_int32_be

  pure subroutine unpack_int32_be(buf, pos, val)
    integer(i8), intent(in)    :: buf(:)
    integer,     intent(inout) :: pos
    integer(ip), intent(out)   :: val

    val = decode_int32_be(buf(pos:pos + 3))
    pos = pos + 4
  end subroutine unpack_int32_be

  pure subroutine pack_real32_be(buf, pos, val)
    integer(i8), intent(inout) :: buf(:)
    integer,     intent(inout) :: pos
    real(wp),    intent(in)    :: val
    integer(ip)                :: iv

    iv = transfer(val, iv)
    call pack_int32_be(buf, pos, iv)
  end subroutine pack_real32_be

  pure subroutine unpack_real32_be(buf, pos, val)
    integer(i8), intent(in)    :: buf(:)
    integer,     intent(inout) :: pos
    real(wp),    intent(out)   :: val
    integer(ip)                :: iv

    call unpack_int32_be(buf, pos, iv)
    val = transfer(iv, val)
  end subroutine unpack_real32_be

  pure subroutine pack_logical_be(buf, pos, val)
    integer(i8), intent(inout) :: buf(:)
    integer,     intent(inout) :: pos
    logical,     intent(in)    :: val

    if (val) then
      call pack_int32_be(buf, pos, 1_ip)
    else
      call pack_int32_be(buf, pos, 0_ip)
    end if
  end subroutine pack_logical_be

  pure subroutine unpack_logical_be(buf, pos, val)
    integer(i8), intent(in)    :: buf(:)
    integer,     intent(inout) :: pos
    logical,     intent(out)   :: val
    integer(ip)                :: iv

    call unpack_int32_be(buf, pos, iv)
    ! Accept both gfortran (1) and ifort/nvfortran (-1) true encodings
    val = (iv /= 0_ip)
  end subroutine unpack_logical_be

  pure subroutine pack_chars(buf, pos, str)
    integer(i8),      intent(inout) :: buf(:)
    integer,          intent(inout) :: pos
    character(len=*), intent(in)    :: str
    integer :: i, n

    n = len(str)
    do i = 1, n
      buf(pos + i - 1) = transfer(str(i:i), 0_i8)
    end do
    pos = pos + n
  end subroutine pack_chars

  pure subroutine unpack_chars(buf, pos, str)
    integer(i8),      intent(in)    :: buf(:)
    integer,          intent(inout) :: pos
    character(len=*), intent(out)   :: str
    integer :: i, n

    n = len(str)
    do i = 1, n
      str(i:i) = transfer(buf(pos + i - 1), ' ')
    end do
    pos = pos + n
  end subroutine unpack_chars

  pure subroutine pack_framed_record(dst, pos, payload, nbytes)
    integer(i8), intent(inout) :: dst(:)
    integer,     intent(inout) :: pos
    integer(i8), intent(in)    :: payload(:)
    integer,     intent(in)    :: nbytes

    call pack_int32_be(dst, pos, int(nbytes, ip))
    dst(pos:pos + nbytes - 1) = payload(1:nbytes)
    pos = pos + nbytes
    call pack_int32_be(dst, pos, int(nbytes, ip))
  end subroutine pack_framed_record

  !---------------------------------------------------------------------
  ! Batched framed header record I/O
  !---------------------------------------------------------------------

  subroutine stream_read_framed(unit, expected_bytes, payload, allow_eof, eof, stat, errmsg, pos)
    integer,          intent(in)            :: unit
    integer,          intent(in)            :: expected_bytes
    integer(i8),      intent(out)           :: payload(:)
    logical,          intent(in)            :: allow_eof
    logical,          intent(out), optional :: eof
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg
    integer(i64),     intent(in),  optional :: pos

    integer(i8)  :: frame(expected_bytes + 8)
    integer      :: ios
    integer(i64) :: pos_before, file_size
    integer(ip)  :: head_marker, tail_marker

    call wpsim_set_ok(stat, errmsg)
    if (present(eof)) eof = .false.

    pos_before = -1_i64
    file_size  = -1_i64
    if (allow_eof) then
      if (present(pos)) then
        inquire(unit=unit, size=file_size, iostat=ios)
        pos_before = pos
      else
        inquire(unit=unit, pos=pos_before, size=file_size, iostat=ios)
      end if
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'Failed to query stream position/size.', stat, errmsg)
        return
      end if
      if (file_size >= 0_i64 .and. pos_before > file_size) then
        if (present(eof)) then
          eof = .true.
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
        end if
        return
      end if
    end if

    if (present(pos)) then
      read(unit, pos=pos, iostat=ios) frame
    else
      read(unit, iostat=ios) frame
    end if
    if (ios == iostat_end) then
      if (allow_eof .and. file_size < 0_i64) then
        if (present(eof)) then
          eof = .true.
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
        end if
        return
      end if
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading framed record.', stat, errmsg)
      return
    else if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading framed record.', stat, errmsg)
      return
    end if

    head_marker = decode_int32_be(frame(1:4))
    if (head_marker /= int(expected_bytes, ip)) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Leading record marker does not match expected WPS v5 layout.', stat, errmsg)
      return
    end if

    tail_marker = decode_int32_be(frame(expected_bytes + 5:expected_bytes + 8))
    if (tail_marker /= head_marker) then
      call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Trailing record marker does not match leading record marker.', stat, errmsg)
      return
    end if

    payload(1:expected_bytes) = frame(5:expected_bytes + 4)
  end subroutine stream_read_framed

  subroutine stream_write_raw_bytes(unit, buf, nbytes, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i8),      intent(in)            :: buf(:)
    integer,          intent(in)            :: nbytes
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer :: ios

    call wpsim_set_ok(stat, errmsg)
    write(unit, iostat=ios) buf(1:nbytes)
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing stream buffer.', stat, errmsg)
    end if
  end subroutine stream_write_raw_bytes

  !---------------------------------------------------------------------
  ! Record markers & vectorized chunked 2-D slab I/O
  !---------------------------------------------------------------------

  subroutine stream_read_rec_begin(unit, expected_bytes, actual_bytes, allow_eof, eof, stat, errmsg)
    integer,          intent(in)            :: unit
    integer(i64),     intent(in)            :: expected_bytes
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

    file_size = -1_i64
    if (allow_eof) then
      inquire(unit=unit, pos=pos_now, size=file_size, iostat=ios)
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'Failed to query stream position/size.', stat, errmsg)
        return
      end if
      if (file_size >= 0_i64 .and. pos_now > file_size) then
        if (present(eof)) then
          eof = .true.
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
        end if
        return
      end if
    end if

    read(unit, iostat=ios) bytes
    if (ios == iostat_end) then
      if (allow_eof .and. file_size < 0_i64) then
        if (present(eof)) then
          eof = .true.
        else
          call wpsim_handle_error(WPSIM_EOF, 'End of file reached.', stat, errmsg)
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

  subroutine stream_read_slab(unit, slab, stat, errmsg)
    integer,          intent(in)            :: unit
    real(wp),         intent(out)           :: slab(:, :)
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    integer                  :: ios
    integer                  :: i, j, jj, j0, nc, ncol_chunk, nx, ny
    integer(ip)              :: v
    integer(ip), allocatable :: ibuf(:, :)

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

    ncol_chunk = max(1, min(ny, SLAB_CHUNK_ELEMS / max(nx, 1)))
    allocate(ibuf(nx, ncol_chunk))

    j0 = 1
    do while (j0 <= ny)
      nc = min(ncol_chunk, ny - j0 + 1)
      read(unit, iostat=ios) ibuf(:, 1:nc)
      if (ios == iostat_end) then
        call wpsim_handle_error(WPSIM_ERR_FORMAT, 'Unexpected end of file while reading slab data.', stat, errmsg)
        return
      else if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while reading slab data.', stat, errmsg)
        return
      end if
      do jj = 1, nc
        j = j0 + jj - 1
        do i = 1, nx
          v = ibuf(i, jj)
          v = ior(ior(ishft(v, 24), ishft(iand(v, BSWAP_MASK1), 8)), &
                  ior(ishft(iand(v, BSWAP_MASK2), -8), ishft(v, -24)))
          slab(i, j) = transfer(v, 0.0_wp)
        end do
      end do
      j0 = j0 + nc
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
    integer                  :: i, j, jj, j0, nc, ncol_chunk, nx, ny
    integer(ip)              :: v
    integer(ip), allocatable :: ibuf(:, :)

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

    ncol_chunk = max(1, min(ny, SLAB_CHUNK_ELEMS / max(nx, 1)))
    allocate(ibuf(nx, ncol_chunk))

    j0 = 1
    do while (j0 <= ny)
      nc = min(ncol_chunk, ny - j0 + 1)
      do jj = 1, nc
        j = j0 + jj - 1
        do i = 1, nx
          v = transfer(slab(i, j), 0_ip)
          ibuf(i, jj) = ior(ior(ishft(v, 24), ishft(iand(v, BSWAP_MASK1), 8)), &
                            ior(ishft(iand(v, BSWAP_MASK2), -8), ishft(v, -24)))
        end do
      end do
      write(unit, iostat=ios) ibuf(:, 1:nc)
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_IO, 'I/O error while writing slab data.', stat, errmsg)
        return
      end if
      j0 = j0 + nc
    end do
  end subroutine stream_write_slab

end module wpsim_stream_io
