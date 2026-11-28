# Read example
add_executable(read_wpsim_example read_wpsim_example.F90)
wpsim_configure_target_options(read_wpsim_example)
target_link_libraries(read_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Write example
add_executable(write_wpsim_example write_wpsim_example.F90)
wpsim_configure_target_options(write_wpsim_example)
target_link_libraries(write_wpsim_example PRIVATE wpsim_io::wpsim_io)

# Register tests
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
