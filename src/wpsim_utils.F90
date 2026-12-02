module wpsim_utils
!-----------------------------------------------------------------------
! Internal shared utility helpers for wpsim_io:
! - Error handling helpers (wpsim_set_ok, wpsim_handle_error)
! - ASCII string utilities (to_lower_ascii, all_digits)
! - File open-mode parsing & WPS path construction
! - hdate normalization & Gregorian civil-calendar epoch-seconds parsing
! - Small-array sorting helpers
! Do not re-export through wpsim_io.
!-----------------------------------------------------------------------
  use iso_fortran_env, only: real64
  use wpsim_constants, only: ip, i64, wp, MAX_FILENAME_LEN,                     &
                             WPSIM_MODE_READ, WPSIM_MODE_WRITE,                 &
                             WPSIM_OK, WPSIM_ERR_INVALID_ARG
  implicit none
  private

  public :: wpsim_set_ok
  public :: wpsim_handle_error
  public :: wpsim_to_lower_ascii
  public :: wpsim_all_digits
  public :: wpsim_parse_open_mode
  public :: wpsim_validate_date_len
  public :: wpsim_join_wps_path
  public :: wpsim_normalize_hdate
  public :: wpsim_parse_hdate_seconds
  public :: wpsim_sort_hdates_asc
  public :: wpsim_sort_levels_desc

contains

  !---------------------------------------------------------------------
  ! Error handling helpers
  !---------------------------------------------------------------------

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

  !---------------------------------------------------------------------
  ! ASCII string helpers
  !---------------------------------------------------------------------

  pure function wpsim_to_lower_ascii(str) result(out)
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
  end function wpsim_to_lower_ascii

  pure logical function wpsim_all_digits(str)
    character(len=*), intent(in) :: str
    integer :: i

    wpsim_all_digits = (len(str) > 0)
    do i = 1, len(str)
      if (str(i:i) < '0' .or. str(i:i) > '9') then
        wpsim_all_digits = .false.
        return
      end if
    end do
  end function wpsim_all_digits

  !---------------------------------------------------------------------
  ! File mode & WPS path helpers
  !---------------------------------------------------------------------

  subroutine wpsim_parse_open_mode(mode, target_mode, is_append, stat, errmsg)
    character(len=*), intent(in),  optional :: mode
    integer(ip),      intent(out)           :: target_mode
    logical,          intent(out)           :: is_append
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    character(len=16) :: mode_str

    call wpsim_set_ok(stat, errmsg)
    target_mode = WPSIM_MODE_READ
    is_append   = .false.

    if (present(mode)) then
      if (len_trim(adjustl(mode)) == 0 .or. len_trim(adjustl(mode)) > len(mode_str)) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Invalid open mode "' // trim(mode) // '": expected "r"/"read", "w"/"write", or "a"/"append".', &
          stat, errmsg)
        return
      end if
      mode_str = wpsim_to_lower_ascii(trim(adjustl(mode)))
    else
      mode_str = 'r'
    end if

    select case (trim(mode_str))
    case ('r', 'read')
      target_mode = WPSIM_MODE_READ
      is_append   = .false.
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
    end select
  end subroutine wpsim_parse_open_mode

  subroutine wpsim_validate_date_len(date_len, stat, errmsg)
    integer(ip),      intent(in)            :: date_len
    integer(ip),      intent(out), optional :: stat
    character(len=*), intent(out), optional :: errmsg

    call wpsim_set_ok(stat, errmsg)
    if (date_len /= 13_ip .and. date_len /= 16_ip .and. date_len /= 19_ip) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'date_len must be 13 (YYYY-MM-DD_HH), 16 (YYYY-MM-DD_HH:MM), or 19 (YYYY-MM-DD_HH:MM:SS).', &
        stat, errmsg)
    end if
  end subroutine wpsim_validate_date_len

  subroutine wpsim_join_wps_path(dir, prefix, date_str, out_path, date_len, stat, errmsg)
    character(len=*),                intent(in)            :: dir
    character(len=*),                intent(in)            :: prefix
    character(len=*),                intent(in)            :: date_str
    character(len=MAX_FILENAME_LEN), intent(out)           :: out_path
    integer(ip),                     intent(in),  optional :: date_len
    integer(ip),                     intent(out), optional :: stat
    character(len=*),                intent(out), optional :: errmsg

    integer :: dlen, plen, tlen, total_len

    call wpsim_set_ok(stat, errmsg)
    out_path = ''

    dlen = len_trim(dir)
    plen = len_trim(prefix)
    tlen = len_trim(date_str)
    if (present(date_len)) then
      tlen = min(int(date_len), tlen)
    end if

    if (dlen == 0 .or. dlen > MAX_FILENAME_LEN) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Directory path must be non-empty and within MAX_FILENAME_LEN.', stat, errmsg)
      return
    end if
    if (tlen <= 0 .or. tlen > 19) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Date string must be non-empty and at most 19 characters (YYYY-MM-DD_hh:mm:ss).', stat, errmsg)
      return
    end if

    ! Strip trailing '/' except for root '/'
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
  end subroutine wpsim_join_wps_path

  !---------------------------------------------------------------------
  ! Date normalization & Gregorian calendar arithmetic
  !---------------------------------------------------------------------

  subroutine wpsim_normalize_hdate(input_date, hdate_out, stat, errmsg)
    character(len=*),  intent(in)            :: input_date
    character(len=24), intent(out)           :: hdate_out
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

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
  end subroutine wpsim_normalize_hdate

  pure logical function is_leap_year(y)
    integer(i64), intent(in) :: y
    is_leap_year = (mod(y, 4_i64) == 0_i64 .and. mod(y, 100_i64) /= 0_i64) .or. &
                   (mod(y, 400_i64) == 0_i64)
  end function is_leap_year

  pure integer(i64) function days_in_month(y, m)
    integer(i64), intent(in) :: y, m
    select case (m)
    case (1_i64, 3_i64, 5_i64, 7_i64, 8_i64, 10_i64, 12_i64)
      days_in_month = 31_i64
    case (4_i64, 6_i64, 9_i64, 11_i64)
      days_in_month = 30_i64
    case (2_i64)
      if (is_leap_year(y)) then
        days_in_month = 29_i64
      else
        days_in_month = 28_i64
      end if
    case default
      days_in_month = 0_i64
    end select
  end function days_in_month

  pure integer(i64) function days_from_civil(y, m, d)
    ! Howard Hinnant's Gregorian civil-date-to-days algorithm (1970-01-01 -> 0)
    integer(i64), intent(in) :: y, m, d
    integer(i64) :: yy, era, yoe, mm, doy, doe

    yy = y
    if (m <= 2_i64) yy = yy - 1_i64
    if (yy >= 0_i64) then
      era = yy / 400_i64
    else
      era = (yy - 399_i64) / 400_i64
    end if
    yoe = yy - era * 400_i64
    if (m > 2_i64) then
      mm = m - 3_i64
    else
      mm = m + 9_i64
    end if
    doy = (153_i64 * mm + 2_i64) / 5_i64 + d - 1_i64
    doe = yoe * 365_i64 + yoe / 4_i64 - yoe / 100_i64 + doy
    days_from_civil = era * 146097_i64 + doe - 719468_i64
  end function days_from_civil

  subroutine wpsim_parse_hdate_seconds(date_str, norm_date, epoch_sec, stat, errmsg)
    character(len=*),  intent(in)            :: date_str
    character(len=24), intent(out)           :: norm_date
    real(real64),      intent(out)           :: epoch_sec
    integer(ip),       intent(out), optional :: stat
    character(len=*),  intent(out), optional :: errmsg

    integer(ip)        :: lstat
    integer(i64)       :: y, m, d, hh, mi, ss, maxd
    integer            :: dlen, ios
    real(real64)       :: frac_sec
    character(len=256) :: lerrmsg

    call wpsim_set_ok(stat, errmsg)
    norm_date = ''
    epoch_sec = 0.0_real64

    call wpsim_normalize_hdate(date_str, norm_date, stat=lstat, errmsg=lerrmsg)
    if (lstat /= WPSIM_OK) then
      call wpsim_handle_error(lstat, trim(lerrmsg), stat, errmsg)
      return
    end if

    dlen = len_trim(norm_date)
    if (dlen < 19) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Invalid hdate "' // trim(date_str) // '": expected YYYY-MM-DD_HH[:MM[:SS[.ffff]]].', &
        stat, errmsg)
      return
    end if

    if (norm_date(5:5) /= '-' .or. norm_date(8:8) /= '-' .or. norm_date(11:11) /= '_' .or. &
        norm_date(14:14) /= ':' .or. norm_date(17:17) /= ':') then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Malformed hdate separators in "' // trim(date_str) // '".', stat, errmsg)
      return
    end if

    if (.not. wpsim_all_digits(norm_date(1:4)) .or. .not. wpsim_all_digits(norm_date(6:7)) .or. &
        .not. wpsim_all_digits(norm_date(9:10)) .or. .not. wpsim_all_digits(norm_date(12:13)) .or. &
        .not. wpsim_all_digits(norm_date(15:16)) .or. .not. wpsim_all_digits(norm_date(18:19))) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Non-numeric date/time digits in "' // trim(date_str) // '".', stat, errmsg)
      return
    end if

    read(norm_date(1:4),   *, iostat=ios) y
    if (ios == 0) read(norm_date(6:7),   *, iostat=ios) m
    if (ios == 0) read(norm_date(9:10),  *, iostat=ios) d
    if (ios == 0) read(norm_date(12:13), *, iostat=ios) hh
    if (ios == 0) read(norm_date(15:16), *, iostat=ios) mi
    if (ios == 0) read(norm_date(18:19), *, iostat=ios) ss
    if (ios /= 0) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Failed parsing numeric date fields in "' // trim(date_str) // '".', stat, errmsg)
      return
    end if

    maxd = days_in_month(y, m)
    if (m < 1_i64 .or. m > 12_i64 .or. d < 1_i64 .or. d > maxd .or. &
        hh < 0_i64 .or. hh > 23_i64 .or. mi < 0_i64 .or. mi > 59_i64 .or. &
        ss < 0_i64 .or. ss > 59_i64) then
      call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
        'Out-of-range calendar date/time in "' // trim(date_str) // '".', stat, errmsg)
      return
    end if

    frac_sec = 0.0_real64
    if (dlen > 19) then
      if (norm_date(20:20) /= '.' .or. .not. wpsim_all_digits(norm_date(21:dlen))) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Malformed fractional seconds in "' // trim(date_str) // '".', stat, errmsg)
        return
      end if
      read(norm_date(20:dlen), *, iostat=ios) frac_sec
      if (ios /= 0) then
        call wpsim_handle_error(WPSIM_ERR_INVALID_ARG, &
          'Failed parsing fractional seconds in "' // trim(date_str) // '".', stat, errmsg)
        return
      end if
    end if

    epoch_sec = real(days_from_civil(y, m, d) * 86400_i64 + hh * 3600_i64 + mi * 60_i64 + ss, real64) &
                + frac_sec
  end subroutine wpsim_parse_hdate_seconds

  !---------------------------------------------------------------------
  ! Small-array sorting helpers
  !---------------------------------------------------------------------

  pure subroutine wpsim_sort_hdates_asc(arr, n)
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
  end subroutine wpsim_sort_hdates_asc

  pure subroutine wpsim_sort_levels_desc(arr, n)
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
  end subroutine wpsim_sort_levels_desc

end module wpsim_utils
