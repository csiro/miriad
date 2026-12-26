# Download PGPLOT from the upstream tarball URL, falling back to
# git@github.com:astroumd/pgplot.git (or HTTPS) if the URL fails.

set(PGPLOT_URL "https://sites.astro.caltech.edu/~tjp/pgplot/macos/pgplot531.tar.gz")
set(PGPLOT_SHA256 "4bcb09a03b19ebfe30e79435a54e641478099e674f4df8a289fdbde3a827f7bf")
set(PGPLOT_GIT_SSH "git@github.com:astroumd/pgplot.git")
set(PGPLOT_GIT_HTTPS "https://github.com/astroumd/pgplot.git")

file(REMOVE_RECURSE "${SRC_DIR}")

message(STATUS "Attempting to download PGPLOT from ${PGPLOT_URL}")
file(DOWNLOAD "${PGPLOT_URL}" "${ARCHIVE}"
  TIMEOUT 30
  STATUS dl_status
)
list(GET dl_status 0 dl_code)
list(GET dl_status 1 dl_msg)

if(dl_code EQUAL 0)
  file(SHA256 "${ARCHIVE}" actual_sha256)
  if(NOT actual_sha256 STREQUAL "${PGPLOT_SHA256}")
    set(dl_code 1)
    set(dl_msg "SHA256 mismatch (got ${actual_sha256}, expected ${PGPLOT_SHA256})")
  endif()
endif()

if(dl_code EQUAL 0)
  message(STATUS "Downloaded PGPLOT tarball successfully; extracting and patching...")
  get_filename_component(PARENT_DIR "${SRC_DIR}" DIRECTORY)
  set(TMP_EXTRACT "${PARENT_DIR}/_pgplot_extract")
  file(REMOVE_RECURSE "${TMP_EXTRACT}")
  file(MAKE_DIRECTORY "${TMP_EXTRACT}")
  execute_process(
    COMMAND "${CMAKE_COMMAND}" -E tar xfz "${ARCHIVE}"
    WORKING_DIRECTORY "${TMP_EXTRACT}"
    RESULT_VARIABLE tar_res
  )
  if(NOT tar_res EQUAL 0)
    message(FATAL_ERROR "Failed to extract ${ARCHIVE}")
  endif()
  file(GLOB extracted_items "${TMP_EXTRACT}/*")
  list(LENGTH extracted_items n_items)
  if(n_items EQUAL 1 AND IS_DIRECTORY "${extracted_items}")
    file(RENAME "${extracted_items}" "${SRC_DIR}")
  else()
    file(RENAME "${TMP_EXTRACT}" "${SRC_DIR}")
  endif()
  file(REMOVE_RECURSE "${TMP_EXTRACT}")

  execute_process(
    COMMAND patch -p1 -i "${PATCH_FILE}"
    WORKING_DIRECTORY "${SRC_DIR}"
    RESULT_VARIABLE patch_res
  )
  if(NOT patch_res EQUAL 0)
    message(FATAL_ERROR "Failed to apply ${PATCH_FILE}")
  endif()
else()
  message(WARNING "PGPLOT URL download failed (${dl_msg}); falling back to ${PGPLOT_GIT_SSH}")
  file(REMOVE "${ARCHIVE}")
  execute_process(
    COMMAND git clone --depth 1 "${PGPLOT_GIT_SSH}" "${SRC_DIR}"
    RESULT_VARIABLE git_res
  )
  if(NOT git_res EQUAL 0)
    message(WARNING "SSH clone failed; trying ${PGPLOT_GIT_HTTPS}")
    file(REMOVE_RECURSE "${SRC_DIR}")
    execute_process(
      COMMAND git clone --depth 1 "${PGPLOT_GIT_HTTPS}" "${SRC_DIR}"
      RESULT_VARIABLE git_https_res
    )
    if(NOT git_https_res EQUAL 0)
      message(FATAL_ERROR "Failed to obtain PGPLOT from URL or GitHub (${PGPLOT_GIT_SSH} / ${PGPLOT_GIT_HTTPS})")
    endif()
  endif()

  # Enable PNDRIV, PSDRIV, and XWDRIV in drivers.list (matching pgplot531.patch)
  file(READ "${SRC_DIR}/drivers.list" drivers_txt)
  string(REGEX REPLACE "(^|\n)! *(PNDRIV|PSDRIV|XWDRIV)" "\\1  \\2" drivers_txt "${drivers_txt}")
  file(WRITE "${SRC_DIR}/drivers.list" "${drivers_txt}")
endif()
