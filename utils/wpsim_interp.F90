program wpsim_interp
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  integer                                      :: argc, i, arg_len, arg_stat, npos
  character(len=MAX_FILENAME_LEN)              :: arg, file1, file2, out_file, out_dir, prefix
  character(len=24), allocatable               :: targets(:)
  integer(ip)                                  :: date_len, stat, ntargets
  logical                                      :: strict, has_out_dir, exist1, exist2
  character(len=256)                           :: errmsg
  character(len=MAX_FILENAME_LEN), allocatable :: pos_args(:)

  argc = command_argument_count()
  if (argc == 1) then
    call get_command_argument(1, arg, length=arg_len, status=arg_stat)
    if (arg_stat == 0 .and. (trim(arg) == '-h' .or. trim(arg) == '--help')) then
      call usage()
      stop 0
    end if
  end if
  if (argc < 4) then
    call usage()
    stop 2
  end if

  strict      = .true.
  has_out_dir = .false.
  out_dir     = ''
  prefix      = 'FILE:'
  date_len    = 13_ip

  allocate(pos_args(argc))
  npos = 0
  i = 1

  do while (i <= argc)
    call get_command_argument(i, arg, length=arg_len, status=arg_stat)
    if (arg_stat /= 0 .or. arg_len == 0 .or. arg_len > len(arg)) then
      call usage()
      stop 2
    end if

    select case (trim(arg))
    case ('-h', '--help')
      call usage()
      stop 0
    case ('--non-strict')
      strict = .false.
      i = i + 1
    case ('--out-dir')
      if (i + 1 > argc) then
        write(error_unit, '(a)') 'Error: --out-dir requires a directory path.'
        call usage()
        stop 2
      end if
      call get_command_argument(i + 1, out_dir, length=arg_len, status=arg_stat)
      if (arg_stat /= 0 .or. arg_len == 0 .or. arg_len > len(out_dir)) then
        call usage()
        stop 2
      end if
      has_out_dir = .true.
      i = i + 2
    case ('--prefix')
      if (i + 1 > argc) then
        write(error_unit, '(a)') 'Error: --prefix requires a string argument.'
        call usage()
        stop 2
      end if
      call get_command_argument(i + 1, prefix, length=arg_len, status=arg_stat)
      if (arg_stat /= 0 .or. arg_len > len(prefix)) then
        call usage()
        stop 2
      end if
      i = i + 2
    case ('--date-len')
      if (i + 1 > argc) then
        write(error_unit, '(a)') 'Error: --date-len requires 13, 16, or 19.'
        call usage()
        stop 2
      end if
      call get_command_argument(i + 1, arg, length=arg_len, status=arg_stat)
      if (arg_stat /= 0 .or. arg_len == 0) then
        call usage()
        stop 2
      end if
      call parse_date_len(trim(arg), date_len, arg_stat)
      if (arg_stat /= 0) then
        write(error_unit, '(a)') 'Error: --date-len must be 13, 16, or 19.'
        call usage()
        stop 2
      end if
      i = i + 2
    case default
      if (arg(1:1) == '-') then
        write(error_unit, '(a, a)') 'Error: unknown option: ', trim(arg)
        call usage()
        stop 2
      end if
      npos = npos + 1
      pos_args(npos) = trim(arg)
      i = i + 1
    end select
  end do

  if (has_out_dir) then
    if (npos < 3) then
      call usage()
      stop 2
    end if
  else
    if (npos /= 4) then
      call usage()
      stop 2
    end if
  end if

  file1 = trim(pos_args(1))
  file2 = trim(pos_args(2))

  inquire(file=trim(file1), exist=exist1)
  if (.not. exist1) then
    write(error_unit, '(a, a)') 'Error: file not found: ', trim(file1)
    stop 1
  end if

  inquire(file=trim(file2), exist=exist2)
  if (.not. exist2) then
    write(error_unit, '(a, a)') 'Error: file not found: ', trim(file2)
    stop 1
  end if

  if (.not. has_out_dir) then
    out_file = trim(pos_args(4))
    call wpsim_interpolate(trim(file1), trim(file2), trim(pos_args(3)), &
                           out_file=trim(out_file), strict=strict,      &
                           stat=stat, errmsg=errmsg)
    if (stat /= WPSIM_OK) then
      write(error_unit, '(a, a)') 'Error: ', trim(errmsg)
      stop 1
    end if
    write(output_unit, '(a, a)') 'Wrote interpolated file: ', trim(out_file)
  else
    ntargets = int(npos - 2, ip)
    allocate(targets(ntargets))
    do i = 1, int(ntargets)
      if (len_trim(pos_args(i + 2)) > 24) then
        write(error_unit, '(a, a)') 'Error: target date too long: ', trim(pos_args(i + 2))
        stop 2
      end if
      targets(i) = trim(pos_args(i + 2))
    end do

    call wpsim_interpolate(trim(file1), trim(file2), targets, &
                           out_dir=trim(out_dir), prefix=trim(prefix), &
                           date_len=date_len, strict=strict,  &
                           stat=stat, errmsg=errmsg)
    if (stat /= WPSIM_OK) then
      write(error_unit, '(a, a)') 'Error: ', trim(errmsg)
      stop 1
    end if
    write(output_unit, '(a, i0, a, a)') 'Wrote ', ntargets, ' interpolated file(s) to ', trim(out_dir)
  end if

contains

  subroutine usage()
    write(error_unit, '(a)') 'Usage:'
    write(error_unit, '(a)') '  wpsim_interp <file1> <file2> <target_date> <out_file> [--non-strict]'
    write(error_unit, '(a)') '  wpsim_interp <file1> <file2> --out-dir <dir> [--prefix <pfx>] [--date-len <13|16|19>] [--non-strict] <date1> [date2 ...]'
    write(error_unit, '(a)') ''
    write(error_unit, '(a)') 'Options:'
    write(error_unit, '(a)') '  --out-dir <dir>        Output directory for one or more target dates'
    write(error_unit, '(a)') '  --prefix <pfx>         Output filename prefix (default: FILE:)'
    write(error_unit, '(a)') '  --date-len <13|16|19>  Date suffix length in output filename (default: 13)'
    write(error_unit, '(a)') '  --non-strict           Interpolate only common (field, xlvl) records'
    write(error_unit, '(a)') ''
    write(error_unit, '(a)') 'Examples:'
    write(error_unit, '(a)') '  wpsim_interp FILE:2026-11-03_00 FILE:2026-11-03_06 2026-11-03_03 FILE:2026-11-03_03'
    write(error_unit, '(a)') '  wpsim_interp FILE:2026-11-03_00 FILE:2026-11-03_06 --out-dir ./ 2026-11-03_01 2026-11-03_02 2026-11-03_03'
  end subroutine usage

  subroutine parse_date_len(str, val, ierr)
    character(len=*), intent(in)  :: str
    integer(ip),      intent(out) :: val
    integer,          intent(out) :: ierr

    val  = 0_ip
    ierr = 1
    if (len_trim(str) == 0) return
    read(str, *, iostat=ierr) val
    if (ierr /= 0) return
    if (val /= 13_ip .and. val /= 16_ip .and. val /= 19_ip) then
      ierr = 1
    end if
  end subroutine parse_date_len

end program wpsim_interp
