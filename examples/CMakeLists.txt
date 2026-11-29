# Read example
add_executable(read_wpsim_example read_wpsim_example.F90)
wpsim_configure_target_options(read_wpsim_example)
target_link_libraries(read_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Write example
add_executable(write_wpsim_example write_wpsim_example.F90)
wpsim_configure_target_options(write_wpsim_example)
target_link_libraries(write_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Multi-file dataset example
add_executable(dataset_wpsim_example dataset_wpsim_example.F90)
wpsim_configure_target_options(dataset_wpsim_example)
target_link_libraries(dataset_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Temporal interpolation example
add_executable(interp_wpsim_example interp_wpsim_example.F90)
wpsim_configure_target_options(interp_wpsim_example)
target_link_libraries(interp_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Register Fortran examples as CTest checks
add_test(
  NAME read_wpsim_example
  COMMAND read_wpsim_example "${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

add_test(
  NAME write_wpsim_example
  COMMAND write_wpsim_example
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

add_test(
  NAME dataset_wpsim_example
  COMMAND dataset_wpsim_example
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

add_test(
  NAME interp_wpsim_example
  COMMAND interp_wpsim_example
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)

# Register Python examples as CTest checks
find_package(Python3 COMPONENTS Interpreter)
if(Python3_FOUND AND BUILD_SHARED_LIBS)
  add_test(
    NAME python_read_write_example
    COMMAND "${Python3_EXECUTABLE}" "${CMAKE_CURRENT_SOURCE_DIR}/python_read_write_example.py"
            "${CMAKE_SOURCE_DIR}/data/FILE:2013-08-11_00"
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  )
  set_tests_properties(python_read_write_example PROPERTIES
    ENVIRONMENT "WPSIM_IO_LIB=$<TARGET_FILE:wpsim_io>;PYTHONPATH=${CMAKE_SOURCE_DIR}/python"
  )

  add_test(
    NAME python_dataset_interp_example
    COMMAND "${Python3_EXECUTABLE}" "${CMAKE_CURRENT_SOURCE_DIR}/python_dataset_interp_example.py"
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  )
  set_tests_properties(python_dataset_interp_example PROPERTIES
    ENVIRONMENT "WPSIM_IO_LIB=$<TARGET_FILE:wpsim_io>;PYTHONPATH=${CMAKE_SOURCE_DIR}/python"
  )
endif()
