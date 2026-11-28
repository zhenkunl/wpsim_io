program test_real8_caller
!-----------------------------------------------------------------------
! Compiled with -fdefault-real-8 / -r8 to verify that wpsim_io preserves
! exact 32-bit IEEE big-endian WPS v5 binary layout regardless of the
! caller's default real precision.
!-----------------------------------------------------------------------
  use iso_fortran_env, only: error_unit, output_unit
  use wpsim_io
  implicit none

  character(len=1024) :: sample_file
  integer             :: arg_len, arg_stat
  real                :: default_real_val
  type(wpsim_file)    :: f
  type(wpsim_record)  :: rec
  real(wp), allocatable :: slab(:, :)
  integer(ip)         :: stat
  logical             :: eof
  character(len=256)  :: errmsg

  if (storage_size(default_real_val) /= 64) then
    write(error_unit, '(a, i0)') 'ERROR: expected 64-bit default real in test_real8_caller, got ', &
      storage_size(default_real_val)
    stop 1
  end if

  if (command_argument_count() >= 1) then
    call get_command_argument(1, sample_file, length=arg_len, status=arg_stat)
  else
    sample_file = 'data/FILE:2013-08-11_00'
  end if

  call f%open(file=trim(sample_file), stat=stat, errmsg=errmsg)
  if (stat /= WPSIM_OK) then
    write(error_unit, '(a, a)') 'FAIL open: ', trim(errmsg)
    stop 1
  end if

  call f%read_next(rec, eof=eof, stat=stat, errmsg=errmsg)
  if (stat /= WPSIM_OK .or. eof) then
    write(error_unit, '(a, a)') 'FAIL read_next: ', trim(errmsg)
    stop 1
  end if

  call rec%get_slab(slab, stat=stat, errmsg=errmsg)
  if (stat /= WPSIM_OK) then
    write(error_unit, '(a, a)') 'FAIL get_slab: ', trim(errmsg)
    stop 1
  end if

  if (rec%get_name() /= 'PMSL' .or. abs(slab(1, 1) - 99104.1016_wp) > 0.05_wp) then
    write(error_unit, '(a, a, g0)') 'FAIL mismatch: ', rec%get_name(), slab(1, 1)
    stop 1
  end if

  call f%close(stat=stat)
  write(output_unit, '(a)') 'PASS: test_real8_caller (caller default real=64-bit, wpsim_io wp=32-bit)'
end program test_real8_caller
