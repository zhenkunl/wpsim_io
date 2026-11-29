cmake_minimum_required(VERSION 3.20)

project(wpsim_io
  VERSION 1.0.0
  LANGUAGES Fortran
)

if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE "Release" CACHE STRING "Build type" FORCE)
endif()

include(GNUInstallDirs)
include(CTest)
include(cmake/compilers.cmake)
if(NOT SKBUILD)
  include(cmake/install.cmake)
endif()

# --------------------------------------------------
# Build options
# --------------------------------------------------
option(BUILD_SHARED_LIBS "Whether shared libraries should be built" TRUE)

# Collect source of the project
add_subdirectory("src")

if(NOT SKBUILD)
  add_subdirectory("utils")

  if(BUILD_TESTING)
    add_subdirectory("examples")
    add_subdirectory("tests")
  endif()
endif()