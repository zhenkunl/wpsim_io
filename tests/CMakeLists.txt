# Core unit test suite
add_executable(test_wpsim_io test_wpsim_io.F90)
wpsim_configure_target_options(test_wpsim_io)
target_link_libraries(test_wpsim_io PRIVATE wpsim_io::wpsim_io)

add_test(
  NAME test_wpsim_io
  COMMAND test_wpsim_io "${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

# Multi-file dataset test suite
add_executable(test_wpsim_dataset test_wpsim_dataset.F90)
wpsim_configure_target_options(test_wpsim_dataset)
target_link_libraries(test_wpsim_dataset PRIVATE wpsim_io::wpsim_io)

add_test(
  NAME test_wpsim_dataset
  COMMAND test_wpsim_dataset "${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

# Temporal interpolation test suite
add_executable(test_wpsim_interp test_wpsim_interp.F90)
wpsim_configure_target_options(test_wpsim_interp)
target_link_libraries(test_wpsim_interp PRIVATE wpsim_io::wpsim_io)

add_test(
  NAME test_wpsim_interp
  COMMAND test_wpsim_interp
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

# Verify downstream caller compiled with 64-bit default real still works cleanly
add_executable(test_real8_caller test_real8_caller.F90)
target_link_libraries(test_real8_caller PRIVATE wpsim_io::wpsim_io)
if(CMAKE_Fortran_COMPILER_ID MATCHES "GNU")
  target_compile_options(test_real8_caller PRIVATE -fdefault-real-8 -Wall -Wextra)
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC" OR CMAKE_Fortran_COMPILER_ID MATCHES "PGI")
  target_compile_options(test_real8_caller PRIVATE -r8)
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "^Intel")
  target_compile_options(test_real8_caller PRIVATE -r8)
endif()

add_test(
  NAME test_real8_caller
  COMMAND test_real8_caller "${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

# Python ctypes API test suite
find_package(Python3 COMPONENTS Interpreter)
if(Python3_FOUND AND BUILD_SHARED_LIBS)
  add_test(
    NAME test_python_api
    COMMAND "${Python3_EXECUTABLE}" "${CMAKE_SOURCE_DIR}/python/tests/test_python_api.py"
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  )
  set_tests_properties(test_python_api PROPERTIES
    ENVIRONMENT "WPSIM_IO_LIB=$<TARGET_FILE:wpsim_io>;PYTHONPATH=${CMAKE_SOURCE_DIR}/python;WPSIM_SAMPLE_FILE=${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
  )
endif()
