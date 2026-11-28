# Build wpsim_dump utility
add_executable(wpsim_dump wpsim_dump.F90)
wpsim_configure_target_options(wpsim_dump)
target_link_libraries(wpsim_dump PRIVATE wpsim_io::wpsim_io)

# Build wpsim_interp utility
add_executable(wpsim_interp wpsim_interp.F90)
wpsim_configure_target_options(wpsim_interp)
target_link_libraries(wpsim_interp PRIVATE wpsim_io::wpsim_io)

# Find the installed shared library relative to the executables.
if(APPLE)
  set_target_properties(wpsim_dump wpsim_interp PROPERTIES
    INSTALL_RPATH "@loader_path/../${CMAKE_INSTALL_LIBDIR}"
  )
elseif(UNIX)
  set_target_properties(wpsim_dump wpsim_interp PROPERTIES
    INSTALL_RPATH "$ORIGIN/../${CMAKE_INSTALL_LIBDIR}"
  )
endif()

# Install executables to ${CMAKE_INSTALL_BINDIR} (normally bin/)
install(
  TARGETS wpsim_dump wpsim_interp
  RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}"
)
