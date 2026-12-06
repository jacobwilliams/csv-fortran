# Fortran compiler flags for csv-fortran.
#
# Sets (in the including scope):
#   FCSV_FORTRAN_FLAGS        - flags for all build types (warnings)
#   FCSV_FORTRAN_FLAGS_DEBUG  - extra flags for Debug builds (runtime checks)
#
# CMake already adds the usual optimization/debug-info flags for each build
# type (e.g. -g for Debug, -O3 for Release), so they are not repeated here.
# These flags are applied PRIVATE to csv-fortran's own targets only.

set(FCSV_FORTRAN_FLAGS "")
set(FCSV_FORTRAN_FLAGS_DEBUG "")

if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
    set(FCSV_FORTRAN_FLAGS -Wall)
    set(FCSV_FORTRAN_FLAGS_DEBUG -fcheck=all -fbacktrace)
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "^Intel")
    if(WIN32)
        set(FCSV_FORTRAN_FLAGS /warn:all)
        set(FCSV_FORTRAN_FLAGS_DEBUG /check:all /traceback)
    else()
        # SHELL: keeps two-word options together (CMake de-duplicates options)
        set(FCSV_FORTRAN_FLAGS "SHELL:-warn all")
        set(FCSV_FORTRAN_FLAGS_DEBUG "SHELL:-check all" -traceback)
    endif()
elseif(CMAKE_Fortran_COMPILER_ID STREQUAL "NAG")
    set(FCSV_FORTRAN_FLAGS_DEBUG -C=all)
endif()
