cmake_minimum_required(VERSION 3.18)
project(ATASDM_READER_SUBSET LANGUAGES C)

find_package(LibXml2 REQUIRED)

file(GLOB SOFA_READER_SRCS "${CMAKE_CURRENT_SOURCE_DIR}/sofa/*.c")

add_library(atasdm STATIC
  asdm/asdm_read.c
  include/errors.c
  include/types.c
  io/io.c
  tables/bdf_reader.c
  tables/free_tables.c
  tables/readers.c
  ${SOFA_READER_SRCS}
)

target_link_libraries(atasdm PUBLIC LibXml2::LibXml2 m)
target_include_directories(atasdm PUBLIC
  "${CMAKE_CURRENT_SOURCE_DIR}"
  "${CMAKE_CURRENT_SOURCE_DIR}/sofa"
)
target_compile_options(atasdm PRIVATE -Wall)
