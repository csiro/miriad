include(ExternalProject)

# Directory where PGPLOT will be built locally
set(PGPLOT_PREFIX ${CMAKE_BINARY_DIR}/pgplot)
set(PGPLOT_SRC_DIR ${PGPLOT_PREFIX}/src/pgplot_ext)

if(CMAKE_SYSTEM_NAME STREQUAL "Darwin")
  set(PGPLOT_PLATFORM darwin)
else()
  set(PGPLOT_PLATFORM linux)
endif()

set(PGPLOT_EXTRA_ARGS "")
if(CMAKE_VERSION VERSION_GREATER_EQUAL 3.24)
  # DOWNLOAD_EXTRACT_TIMESTAMP is only recognized by ExternalProject_Add on
  # CMake >= 3.24; on older versions it gets silently swallowed into the
  # preceding PATCH_COMMAND argument list, corrupting the patch invocation.
  list(APPEND PGPLOT_EXTRA_ARGS DOWNLOAD_EXTRACT_TIMESTAMP TRUE)
endif()

ExternalProject_Add(pgplot_ext
  DOWNLOAD_COMMAND
    ${CMAKE_COMMAND}
    -DSRC_DIR=${PGPLOT_SRC_DIR}
    -DARCHIVE=${PGPLOT_PREFIX}/src/pgplot531.tar.gz
    -DPATCH_FILE=${CMAKE_SOURCE_DIR}/patches/pgplot531.patch
    -P ${CMAKE_CURRENT_SOURCE_DIR}/download_pgplot.cmake
  PREFIX ${PGPLOT_PREFIX}
  SOURCE_SUBDIR .
  CONFIGURE_COMMAND
    ${CMAKE_COMMAND} -E chdir ${PGPLOT_SRC_DIR}
    ${PGPLOT_SRC_DIR}/makemake . ${PGPLOT_PLATFORM} gfortran_gcc
  BUILD_COMMAND make -j1
  INSTALL_COMMAND ""
  BUILD_IN_SOURCE 1
  PATCH_COMMAND ""
  ${PGPLOT_EXTRA_ARGS}
)

# Define an imported library target for the built PGPLOT static library
add_library(pgplot STATIC IMPORTED GLOBAL)

# Declare where the built static library lives
set_target_properties(pgplot PROPERTIES
  IMPORTED_LOCATION ${PGPLOT_SRC_DIR}/libpgplot.a
  INTERFACE_INCLUDE_DIRECTORIES ${PGPLOT_SRC_DIR}
)

# Ensure the pgplot target depends on the build step

add_dependencies(pgplot pgplot_ext)

# Custom command to declare cpgplot.h as an output depending on pgplot_ext
add_custom_command(
  OUTPUT ${PGPLOT_SRC_DIR}/cpgplot.h
  DEPENDS pgplot_ext
  COMMAND ${CMAKE_COMMAND} -E echo "Header cpgplot.h is present after pgplot_ext"
  COMMENT "Declaring cpgplot.h as a generated header"
)

# Custom target for pgplot headers
add_custom_target(pgplot_headers DEPENDS ${PGPLOT_SRC_DIR}/cpgplot.h)

# Ensure pgplot depends on the headers as well
add_dependencies(pgplot pgplot_headers)

# Install grfont.dat and rgb.txt from the PGPLOT source directory into lib
install(FILES
  ${PGPLOT_SRC_DIR}/grfont.dat
  ${PGPLOT_SRC_DIR}/rgb.txt
  DESTINATION lib
)

install(PROGRAMS
  ${PGPLOT_SRC_DIR}/pgxwin_server
  DESTINATION bin
)
