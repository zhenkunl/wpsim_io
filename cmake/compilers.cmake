# Configure compiler diagnostic and optimization flags per target (PRIVATE)
# Endianness and 4-byte record markers are handled directly via standard Fortran
# stream I/O in wpsim_stream_io.F90, so no global byte-swap flags are required.
function(wpsim_configure_target_options target_name)
  if(CMAKE_Fortran_COMPILER_ID MATCHES "GNU")
    target_compile_options(${target_name} PRIVATE
      -ffree-line-length-none
      -Wall
      -Wextra
      $<$<CONFIG:Debug>:-g -O0 -fbacktrace -fcheck=all>
      $<$<NOT:$<CONFIG:Debug>>:-O3>
    )
  elseif(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC" OR CMAKE_Fortran_COMPILER_ID MATCHES "PGI")
    target_compile_options(${target_name} PRIVATE
      -Mextend
      $<$<CONFIG:Debug>:-g -O0 -Mbounds -Mchkptr -Ktrap=fp>
      $<$<NOT:$<CONFIG:Debug>>:-O3>
    )
  elseif(CMAKE_Fortran_COMPILER_ID MATCHES "^Intel") # ifort, ifx
    target_compile_options(${target_name} PRIVATE
      $<$<CONFIG:Debug>:-g -O0 -traceback -check all -fpe0>
      $<$<NOT:$<CONFIG:Debug>>:-O3>
    )
  endif()
endfunction()
