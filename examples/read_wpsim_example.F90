program read_wpsim_example
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  character(len=1024)   :: sample_file
  integer               :: argc, arg_len, arg_stat
  type(wpsim_file)      :: im_file
  type(wpsim_record)    :: rec
  real(wp), allocatable :: slab(:, :)
  integer(ip)           :: stat
  character(len=256)    :: errmsg

  argc = command_argument_count()
  if (argc >= 1) then
    call get_command_argument(1, sample_file, length=arg_len, status=arg_stat)
    if (arg_stat /= 0 .or. arg_len == 0) then
      write(error_unit, '(a)') 'Error: invalid input file argument.'
      stop 1
    end if
  else
    sample_file = 'data/FILE:2013-08-11_00'
  end if

  call im_file%open(file=trim(sample_file), mode='r', stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%read(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  write(output_unit, '(a, i0)') 'Total records read: ', im_file%num_records()

  if (im_file%num_records() > 0_ip) then
    call im_file%get_record(1_ip, rec, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)

    call rec%get_slab(slab, stat=stat, errmsg=errmsg)
    call check_status(stat, errmsg)

    write(output_unit, '(a, a, a, i0, a, i0, a, g0)') 'First record: ', rec%get_name(), &
      ' (', rec%get_nx(), ' x ', rec%get_ny(), '), DATA(1,1) = ', slab(1, 1)
  end if

  call im_file%print(n=5_ip, stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

  call im_file%close(stat=stat, errmsg=errmsg)
  call check_status(stat, errmsg)

contains

  subroutine check_status(code, msg)
    integer(ip),      intent(in) :: code
    character(len=*), intent(in) :: msg

    if (code /= WPSIM_OK) then
      write(error_unit, '(a, a)') 'Error: ', trim(msg)
      stop 1
    end if
  end subroutine check_status

end program read_wpsim_example
