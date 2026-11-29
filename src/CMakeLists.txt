set(dir "${CMAKE_CURRENT_SOURCE_DIR}")
set(
  srcs
  "${dir}/wpsim_constants.F90"
  "${dir}/wpsim_utils.F90"
  "${dir}/wpsim_stream_io.F90"
  "${dir}/wpsim_projection.F90"
  "${dir}/wpsim_fields.F90"
  "${dir}/wpsim_files.F90"
  "${dir}/wpsim_dataset.F90"
  "${dir}/wpsim_interp.F90"
  "${dir}/wpsim_io.F90"
  "${dir}/wpsim_c_api.F90"
)

set(
  MODULE_OUTPUT_DIR
  "${CMAKE_CURRENT_BINARY_DIR}/include"
)

# Create library target
add_library(
  "${PROJECT_NAME}"
  "${srcs}"
)
add_library(
  "${PROJECT_NAME}::${PROJECT_NAME}"
  ALIAS "${PROJECT_NAME}"
)

wpsim_configure_target_options("${PROJECT_NAME}")

set_target_properties(
  "${PROJECT_NAME}"
  PROPERTIES
  POSITION_INDEPENDENT_CODE TRUE
  OUTPUT_NAME "${PROJECT_NAME}"
  VERSION "${PROJECT_VERSION}"
  SOVERSION "${PROJECT_VERSION_MAJOR}"
  Fortran_MODULE_DIRECTORY "${MODULE_OUTPUT_DIR}"
)

target_include_directories(
  "${PROJECT_NAME}"
  INTERFACE
  $<BUILD_INTERFACE:${MODULE_OUTPUT_DIR}>
  $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
)

# Export / install targets
if(SKBUILD)
  if(APPLE)
    set_target_properties("${PROJECT_NAME}" PROPERTIES INSTALL_NAME_DIR "@loader_path")
  endif()
  install(
    TARGETS "${PROJECT_NAME}"
    LIBRARY DESTINATION wpsim_io
    RUNTIME DESTINATION wpsim_io
  )
else()
  install(
    TARGETS
    "${PROJECT_NAME}"
    EXPORT
    "${PROJECT_NAME}-targets"
    LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
    ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
  )

  install(
    DIRECTORY "${MODULE_OUTPUT_DIR}/"
    DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
    FILES_MATCHING
    PATTERN "*.mod"
    PATTERN "*.smod"
  )

  install(
    FILES "${CMAKE_SOURCE_DIR}/include/wpsim_io.h"
    DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
  )
endif()
