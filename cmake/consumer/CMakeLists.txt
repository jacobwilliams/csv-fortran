# A minimal downstream project, used to test that csv-fortran can be consumed
# by other CMake projects, either:
#
#  * as a subproject:  -DCSV_FORTRAN_SOURCE_DIR=/path/to/csv-fortran
#    (the same thing FetchContent does), or
#  * as an installed package via find_package():
#    -DCMAKE_PREFIX_PATH=/path/to/install

cmake_minimum_required(VERSION 3.17...4.5)
project(csv_fortran_consumer LANGUAGES Fortran)

set(CSV_FORTRAN_SOURCE_DIR "" CACHE PATH "csv-fortran source tree to use as a subproject")

if(CSV_FORTRAN_SOURCE_DIR)
    add_subdirectory("${CSV_FORTRAN_SOURCE_DIR}" csv-fortran)
    if(CSV_FORTRAN_BUILD_TESTS)
        message(FATAL_ERROR "csv-fortran tests should be off when it is a subproject")
    endif()
else()
    find_package(csv-fortran REQUIRED)
endif()

add_executable(consumer consumer.f90)
target_link_libraries(consumer PRIVATE csv-fortran::fcsv)

enable_testing()
add_test(NAME consumer COMMAND consumer)
