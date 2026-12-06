cmake_minimum_required(VERSION 3.17)

# Keep the version in sync with fpm.toml
file(STRINGS "${CMAKE_CURRENT_SOURCE_DIR}/fpm.toml" _fcsv_version_line
     REGEX "^version *= *\"[0-9.]+\"")
string(REGEX REPLACE "^version *= *\"([0-9.]+)\".*" "\\1" _fcsv_version "${_fcsv_version_line}")

project(csv-fortran
        LANGUAGES Fortran
        VERSION "${_fcsv_version}"
        DESCRIPTION "A modern Fortran library for reading and writing CSV (comma-separated value) files."
        HOMEPAGE_URL "https://github.com/jacobwilliams/csv-fortran")

# Are we the main project, or included by another one (add_subdirectory/FetchContent)?
if(CMAKE_SOURCE_DIR STREQUAL CMAKE_CURRENT_SOURCE_DIR)
    set(CSV_FORTRAN_IS_TOP_LEVEL ON)
else()
    set(CSV_FORTRAN_IS_TOP_LEVEL OFF)
endif()

# Append local CMake module directory
list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")

###############################################################################
## Options ####################################################################
###############################################################################

# Set fortran compiler with environment variable FC or CMake option
# -D CMAKE_Fortran_COMPILER

option(CSV_FORTRAN_BUILD_TESTS "Build and register the csv-fortran tests" ${CSV_FORTRAN_IS_TOP_LEVEL})
option(CSV_FORTRAN_INSTALL "Generate install rules for csv-fortran" ${CSV_FORTRAN_IS_TOP_LEVEL})

if(CSV_FORTRAN_IS_TOP_LEVEL)
    # Show your work...
    set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

    # Default to a debug build (matches the historical behavior of this project)
    if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
        set(CMAKE_BUILD_TYPE Debug CACHE STRING "Build type" FORCE)
        set_property(CACHE CMAKE_BUILD_TYPE PROPERTY STRINGS Debug Release RelWithDebInfo MinSizeRel)
    endif()
endif()

###############################################################################
## Dependencies and CMake Modules  ############################################
###############################################################################

# Set default installation paths; should be invoked after setting project language(s)
include(GNUInstallDirs)

# Manage Fortran compiler options
include(FortranHelper)

set(CSV_FORTRAN_MODULE_INSTALL_DIR "${CMAKE_INSTALL_INCLUDEDIR}/${PROJECT_NAME}"
    CACHE STRING "Install directory (relative to prefix) for the Fortran .mod files")

###############################################################################
## Build ######################################################################
###############################################################################

# Warnings are always on; runtime checks only in Debug builds.
# These are PRIVATE so they do not leak into projects that link to fcsv.
set(FCOPTS ${FCOPT_WALL})
set(FCOPTS_DEBUG
    ${FCOPT_FCHECKALL}
    ${FCOPT_DEBUG}
    ${FCOPT_BACKTRACE}
    ${FCOPT_NO_OPTIMIZATION}
)
message(STATUS "Fortran compiler options for csv-fortran: ${FCOPTS} (Debug adds: ${FCOPTS_DEBUG})")

set(FCSV_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/src")
set(FCSV_SOURCES
    "${FCSV_SOURCE_DIR}/csv_kinds.f90"
    "${FCSV_SOURCE_DIR}/csv_parameters.f90"
    "${FCSV_SOURCE_DIR}/csv_utilities.f90"
    "${FCSV_SOURCE_DIR}/csv_module.F90"
)

# Library target. Static by default; honors BUILD_SHARED_LIBS.
set(LIBFCSV_NAME fcsv)
set(LIBFCSV_FORTRAN_MODULE_DIR "${CMAKE_CURRENT_BINARY_DIR}/${LIBFCSV_NAME}_include")
file(MAKE_DIRECTORY "${LIBFCSV_FORTRAN_MODULE_DIR}")

add_library(${LIBFCSV_NAME} ${FCSV_SOURCES})
add_library(${PROJECT_NAME}::${LIBFCSV_NAME} ALIAS ${LIBFCSV_NAME})

set_target_properties(${LIBFCSV_NAME} PROPERTIES
    Fortran_MODULE_DIRECTORY "${LIBFCSV_FORTRAN_MODULE_DIR}"
    VERSION "${PROJECT_VERSION}"
)

# Consumers need the .mod files on their include path
target_include_directories(${LIBFCSV_NAME} PUBLIC
    $<BUILD_INTERFACE:${LIBFCSV_FORTRAN_MODULE_DIR}>
    $<INSTALL_INTERFACE:${CSV_FORTRAN_MODULE_INSTALL_DIR}>
)

target_compile_options(${LIBFCSV_NAME} PRIVATE
    ${FCOPTS}
    $<$<CONFIG:Debug>:${FCOPTS_DEBUG}>
)

###############################################################################
## Install and export #########################################################
###############################################################################

if(CSV_FORTRAN_INSTALL)
    include(CMakePackageConfigHelpers)

    install(TARGETS ${LIBFCSV_NAME}
        EXPORT ${PROJECT_NAME}-targets
        ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
        LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
        RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}"
    )

    # All the module files (csv_module.mod depends on the others)
    install(DIRECTORY "${LIBFCSV_FORTRAN_MODULE_DIR}/"
        DESTINATION "${CSV_FORTRAN_MODULE_INSTALL_DIR}"
        FILES_MATCHING
        PATTERN "*.mod"
        PATTERN "*.smod"
    )

    # Allow find_package(csv-fortran) and target csv-fortran::fcsv
    set(CSV_FORTRAN_CMAKE_INSTALL_DIR "${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME}")

    install(EXPORT ${PROJECT_NAME}-targets
        NAMESPACE ${PROJECT_NAME}::
        DESTINATION "${CSV_FORTRAN_CMAKE_INSTALL_DIR}"
    )

    configure_package_config_file(
        "${CMAKE_CURRENT_SOURCE_DIR}/cmake/csv-fortranConfig.cmake.in"
        "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake"
        INSTALL_DESTINATION "${CSV_FORTRAN_CMAKE_INSTALL_DIR}"
    )
    write_basic_package_version_file(
        "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake"
        VERSION "${PROJECT_VERSION}"
        COMPATIBILITY SameMajorVersion
    )
    install(FILES
        "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake"
        "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake"
        DESTINATION "${CSV_FORTRAN_CMAKE_INSTALL_DIR}"
    )
endif()

###############################################################################
## Testing ####################################################################
###############################################################################

if(CSV_FORTRAN_BUILD_TESTS)

    # Needed for valgrind (usually only enable_testing() is needed)
    include(CTest)
    enable_testing()

    set(TEST_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/test")
    set(TEST_DIR "${CMAKE_CURRENT_BINARY_DIR}/test")

    # Test input and reference data go in ${TEST_DIR}/files; the tests are run
    # from ${TEST_DIR} and write their output files there.
    file(MAKE_DIRECTORY "${TEST_DIR}")
    add_test(NAME fcsv_test_setup
        COMMAND ${CMAKE_COMMAND} -E copy_directory
                "${CMAKE_CURRENT_SOURCE_DIR}/files" "${TEST_DIR}/files"
    )
    set_tests_properties(fcsv_test_setup PROPERTIES FIXTURES_SETUP fcsv_files)

    # Every test program in test/ is built and run. A test passes if it exits normally.
    file(GLOB FCSV_TEST_SOURCES CONFIGURE_DEPENDS "${TEST_SOURCE_DIR}/*.f90")
    foreach(test_src IN LISTS FCSV_TEST_SOURCES)
        get_filename_component(test_name "${test_src}" NAME_WE)
        add_executable(${test_name} "${test_src}")
        target_link_libraries(${test_name} PRIVATE ${LIBFCSV_NAME})
        target_compile_options(${test_name} PRIVATE
            ${FCOPTS}
            $<$<CONFIG:Debug>:${FCOPTS_DEBUG}>
        )
        # keep the test programs' .mod files out of the library's module directory
        set_target_properties(${test_name} PROPERTIES
            Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/test_mod/${test_name}"
        )
        add_test(NAME ${test_name} COMMAND ${test_name})
        set_tests_properties(${test_name} PROPERTIES
            WORKING_DIRECTORY "${TEST_DIR}"
            FIXTURES_REQUIRED fcsv_files
            TIMEOUT 30
        )
    endforeach()

    # csv_test writes these files; compare them with the reference data.
    # (They are written with explicit formats, so they are compiler-independent.)
    set_tests_properties(csv_test PROPERTIES FIXTURES_SETUP fcsv_csv_test_output)
    foreach(out_file IN ITEMS test_write.csv test2.csv)
        add_test(NAME compare_${out_file}
            COMMAND ${CMAKE_COMMAND} -E compare_files --ignore-eol
                    "${out_file}" "files/${out_file}.ref"
        )
        set_tests_properties(compare_${out_file} PROPERTIES
            WORKING_DIRECTORY "${TEST_DIR}"
            FIXTURES_REQUIRED "fcsv_files;fcsv_csv_test_output"
            TIMEOUT 30
        )
    endforeach()

    # Build a downstream project that pulls in csv-fortran with add_subdirectory()
    # (as FetchContent does), then run its test.
    set(_fcsv_consumer_options
        "-DCSV_FORTRAN_SOURCE_DIR=${CMAKE_CURRENT_SOURCE_DIR}"
        "-DCMAKE_Fortran_COMPILER=${CMAKE_Fortran_COMPILER}"
    )
    if(CMAKE_BUILD_TYPE)
        list(APPEND _fcsv_consumer_options "-DCMAKE_BUILD_TYPE=${CMAKE_BUILD_TYPE}")
    endif()
    add_test(NAME cmake_consumer_subdirectory
        COMMAND ${CMAKE_CTEST_COMMAND}
            --build-and-test
                "${CMAKE_CURRENT_SOURCE_DIR}/cmake/consumer"
                "${CMAKE_CURRENT_BINARY_DIR}/consumer_subdirectory"
            --build-generator "${CMAKE_GENERATOR}"
            --build-config $<CONFIG>
            --build-options ${_fcsv_consumer_options}
            --test-command ${CMAKE_CTEST_COMMAND} --output-on-failure -C $<CONFIG>
    )
    set_tests_properties(cmake_consumer_subdirectory PROPERTIES TIMEOUT 300)

endif()

###############################################################################
## Analysis ###################################################################
###############################################################################

# If valgrind or equivalent is available, memory leak/access tests can be run
# with:
# ctest -T memcheck
#
# Manual memory checks:
# valgrind --leak-check=full --track-origins=yes --show-leak-kinds=all <command [opts] [args]>
# "c:\Program Files (x86)\Dr. Memory\bin64\drmemory.exe" -ignore_kernel <command [opts] [args]>

###############################################################################
## Documentation ##############################################################
###############################################################################

# TODO: Use add_custom_target() to run FORD against source tree then
#       use install() to package resulting documentation

###############################################################################
## Packaging ##################################################################
###############################################################################

# Only when building csv-fortran by itself (not as a subproject)
if(CSV_FORTRAN_IS_TOP_LEVEL AND CSV_FORTRAN_INSTALL)

# WiX installer search directories (root and binary directories)
# Note the quotes around the entire combination of option, type specifier, and value
# -D "WIX_BINARY_DIR:PATH=/Program Files (x86)/WiX Toolset v3.11/bin"
# Only one of these options is necessary; "/bin" is appended to WIX_ROOT_DIR for detecting WiX binaries
# If possible, just set WIX_BINARY_DIR to the directory containing candle.exe and light.exe
set(WIX_BINARY_DIR "/Program Files (x86)/WiX Toolset v3.11/bin" CACHE PATH "Path to WiX binaries")
set(WIX_ROOT_DIR "/Program Files (x86)/WiX Toolset v3.11" CACHE PATH "Path to WiX installation")

# Set package metadata
set(CPACK_PACKAGE_NAME "${PROJECT_NAME}")
set(CPACK_PACKAGE_VERSION_MAJOR "${PROJECT_VERSION_MAJOR}")
set(CPACK_PACKAGE_VERSION_MINOR "${PROJECT_VERSION_MINOR}")
set(CPACK_PACKAGE_VERSION_PATCH "${PROJECT_VERSION_PATCH}")
set(CPACK_PACKAGE_VERSION "${PROJECT_VERSION}")
set(CPACK_PACKAGE_DESCRIPTION_SUMMARY "${PROJECT_DESCRIPTION}")
set(CPACK_PACKAGE_CONTACT "Jacob Williams")
set(CPACK_PACKAGE_DESCRIPTION_FILE "${CMAKE_CURRENT_SOURCE_DIR}/README.md")
set(CPACK_PACKAGE_HOMEPAGE_URL "${PROJECT_HOMEPAGE_URL}")
# See https://spdx.org/licenses/
set(SPDX_LICENSE_TAG "BSD-3-Clause")
set(CPACK_RESOURCE_FILE_LICENSE "${CMAKE_CURRENT_SOURCE_DIR}/LICENSE")
# Note: This should not change for the life of the product
# Generated from guidgen.exe
set(CPACK_WIX_UPGRADE_GUID "C4EE52E4-336B-4702-97EA-8F3A192365BF")
# Base installation directory for the NSIS installer
set(CPACK_PACKAGE_INSTALL_DIRECTORY "${CPACK_PACKAGE_NAME}-${CPACK_PACKAGE_VERSION}")

# Data files
install(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}/files/"
    DESTINATION files)

# Documentation files
install(FILES LICENSE README.md
    DESTINATION doc)

# Test files (source files; test data is in ./files)
install(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}/test/"
    DESTINATION test
    FILES_MATCHING
    PATTERN *.f90
)

list(APPEND CPACK_GENERATOR ZIP)

if(WIN32)
    # Set up NSIS
    find_package(NSIS)
    if(NSIS_FOUND)
        # set(CPACK_NSIS_MUI_ICON "${CMAKE_CURRENT_SOURCE_DIR}/img/csv-fortran-icon.ico")
        # set(CPACK_NSIS_MUI_UNIICON "${CMAKE_CURRENT_SOURCE_DIR}/img/csv-fortran-icon.ico")
        set(CPACK_NSIS_INSTALLED_ICON_NAME "Uninstall.exe")
        set(CPACK_NSIS_HELP_LINK "${CPACK_PACKAGE_HOMEPAGE_URL}")
        set(CPACK_NSIS_URL_INFO_ABOUT "${CPACK_PACKAGE_HOMEPAGE_URL}")
        set(CPACK_NSIS_MODIFY_PATH ON)
        set(CPACK_NSIS_ENABLE_UNINSTALL_BEFORE_INSTALL ON)

        list(APPEND CPACK_GENERATOR NSIS)
    endif()

    # NuGet
    # TODO: Find a more robust means of detecting whether NuGet is available
    find_program(NUGET_EXECUTABLE nuget)
    if(NUGET_EXECUTABLE)

        install(FILES LICENSE
            RENAME LICENSE.txt
            DESTINATION doc)

        # install(FILES "${CMAKE_CURRENT_SOURCE_DIR}/img/csv-fortran-icon.png"
        #     DESTINATION img)

        # set(CPACK_NUGET_COMPONENT_INSTALL OFF)
        set(CPACK_NUGET_PACKAGE_NAME "${CPACK_PACKAGE_NAME}")
        set(CPACK_NUGET_PACKAGE_VERSION "${CPACK_PACKAGE_VERSION}")
        set(CPACK_NUGET_PACKAGE_DESCRIPTION "A CSV library for Modern Fortran")
        set(CPACK_NUGET_PACKAGE_AUTHORS jacobwilliams)
        set(CPACK_NUGET_PACKAGE_TITLE "${CPACK_PACKAGE_NAME}")
        set(CPACK_NUGET_PACKAGE_OWNERS jacobwilliams)
        set(CPACK_NUGET_PACKAGE_HOMEPAGE_URL "${CPACK_PACKAGE_HOMEPAGE_URL}")
        # LicenseURL is deprecated; how to set License with CMake/CPack?
        # set(CPACK_NUGET_PACKAGE_LICENSE "${CMAKE_CURRENT_SOURCE_DIR}/LICENSE")
        # set(CPACK_NUGET_PACKAGE_LICENSEURL "https://github.com/jacobwilliams/csv-fortran/blob/master/LICENSE")
        set(CPACK_NUGET_PACKAGE_LICENSE_EXPRESSION "${SPDX_LICENSE_TAG}")
        # set(CPACK_NUGET_PACKAGE_LICENSE_FILE_NAME "doc/LICENSE.txt")
        #    A URL for a 64x64 image with transparency background to use as the icon for the package in UI display.
        # set(CPACK_NUGET_PACKAGE_ICONURL "https://example.com/img/csv-fortran-icon.png")
        # set(CPACK_NUGET_PACKAGE_ICON "img/csv-fortran-icon.png")
        set(CPACK_NUGET_PACKAGE_DESCRIPTION_SUMMARY "${CPACK_PACKAGE_DESCRIPTION_SUMMARY}")
        set(CPACK_NUGET_PACKAGE_RELEASE_NOTES "Experimental version for testing NuGet packaging. For information only.")
        set(CPACK_NUGET_PACKAGE_COPYRIGHT "Copyright 2021, Jacob Williams")
        set(CPACK_NUGET_PACKAGE_LANGUAGE "en_US")
        #    A space-delimited list of tags and keywords that describe the package and aid discoverability of packages through search and filtering.
        set(CPACK_NUGET_PACKAGE_TAGS "CSV" "comma separated values" "Fortran")
# 	# Repository info
# 	set(CPACK_NUGET_PACKAGE_REPOSITORY_TYPE "git")
# 	set(CPACK_NUGET_PACKAGE_REPOSITORY_URL "https://github.com/jacobwilliams/csv-fortran.git")
# 	set(CPACK_NUGET_PACKAGE_REPOSITORY_BRANCH "1.2.1")
# 	set(CPACK_NUGET_PACKAGE_REPOSITORY_COMMIT "77a50e78c52<your_hash_here>7bba3bd655b4400b")
        #    A list of package dependencies.
        # set(CPACK_NUGET_PACKAGE_DEPENDENCIES TBD)
        #    A version specification for the particular dependency, where <dependency> is an item of the dependency list (see above) transformed with MAKE_C_IDENTIFIER function of string() command.
        # CPACK_NUGET_PACKAGE_DEPENDENCIES_<dependency>_VERSION
        #
        set(CPACK_NUGET_PACKAGE_DEBUG OFF)

        list(APPEND CPACK_GENERATOR NuGet)
    endif()

    # Set up WIX
    # These config variables are set at the top of CMakeLists.txt
    # set(WIX_BINARY_DIR "/Program Files (x86)/WiX Toolset v3.11/bin" CACHE PATH "Path to WiX binaries")
    # set(WIX_ROOT_DIR "/Program Files (x86)/WiX Toolset v3.11" CACHE PATH "Path to WiX installation")
    find_package(WIX)
    if(WIX_FOUND)
        message(STATUS "WIX was found: WIX_FOUND = ${WIX_FOUND}")
        # Manually tell CPack where find_package() found WIX...
        set(CPACK_WIX_ROOT "${WIX_ROOT}")
        # Manually convert LICENSE to RTF format because WIX/CPack is stupid
        set(WIX_LICENSE_FILE "${CMAKE_CURRENT_SOURCE_DIR}/LICENSE.rtf")
        set(CPACK_WIX_LICENSE_RTF "${WIX_LICENSE_FILE}")
        install(FILES "${WIX_LICENSE_FILE}" DESTINATION doc)
        # set(CPACK_WIX_PRODUCT_ICON "${CMAKE_CURRENT_SOURCE_DIR}/img/csv-fortran-icon.ico")

        list(APPEND CPACK_GENERATOR WIX)
    else()
        message(STATUS "WIX was not found: WIX_FOUND = ${WIX_FOUND}")
    endif()
else()
    list(APPEND CPACK_GENERATOR TGZ TBZ2)
    if(APPLE)
        # Set up DRAGNDROP
        # Add DragNDrop properties
        set(CPACK_DMG_VOLUME_NAME "${CPACK_PACKAGE_NAME} v${CPACK_PACKAGE_VERSION}")
#        set(CPACK_DMG_FORMAT "UDZO")
        set(CPACK_DMG_FORMAT "UDBZ")
#*       CPACK_DMG_DS_STORE
#*       CPACK_DMG_DS_STORE_SETUP_SCRIPT
#*       CPACK_DMG_BACKGROUND_IMAGE
#        CPACK_DMG_DISABLE_APPLICATIONS_SYMLINK
#        CPACK_DMG_SLA_DIR
#        CPACK_DMG_SLA_LANGUAGES
#        CPACK_DMG_<component>_FILE_NAME
#        CPACK_COMMAND_HDIUTIL
#        CPACK_COMMAND_SETFILE
#        CPACK_COMMAND_REZ
        list(APPEND CPACK_GENERATOR DragNDrop)
    else()
        # Set up DEB
        # TODO: Find a more robust means of detecting whether debian packaging should be enabled
        # Note that readelf is not strictly necessary but platform is assumed
        # Debian-ish if it's present
        find_program(READELF_EXECUTABLE readelf)
        if(READELF_EXECUTABLE)
            set(CPACK_DEBIAN_PACKAGE_DESCRIPTION
"${CPACK_PACKAGE_DESCRIPTION_SUMMARY}")
            # set(CPACK_DEBIAN_PACKAGE_ARCHITECTURE "any")
            # Auto-detect dependencies
            set(CPACK_DEBIAN_PACKAGE_SHLIBDEPS ON)
            # Hack to find internal libraries - see https://gitlab.kitware.com/cmake/cmake/-/issues/17447
            # list(APPEND CMAKE_INSTALL_RPATH
            #     "$ORIGIN/../lib/graphviz"
            # )
            # A better solution is to set LD_LIBRARY_PATH when running CPack or `make package`
            # Exanple: LD_LIBRARY_PATH=./_CPack_Packages/Linux/DEB/Graphviz-2.45.0-Linux/usr/lib/graphviz:${LD_LIBRARY_PATH} make package
            # Exanple: LD_LIBRARY_PATH=./_CPack_Packages/Linux/DEB/Graphviz-2.45.0-Linux/usr/lib/graphviz:${LD_LIBRARY_PATH} cpack -G DEB
            # Build multiple packages
            set(CPACK_DEB_COMPONENT_INSTALL ON)
            set(CPACK_DEBIAN_ENABLE_COMPONENT_DEPENDS ON)
            # set(CPACK_DEBIAN_PACKAGE_DEBUG ON)
            # Turn off for executable-only; only needed for packaging libraries
            set(CPACK_DEBIAN_PACKAGE_GENERATE_SHLIBS OFF)

            list(APPEND CPACK_GENERATOR DEB)
        endif()

        # Set up RPM
        # TODO: Find a more robust means of detecting whether RPM generator is available
        find_program(RPMBUILD_EXECUTABLE rpmbuild)
        if(RPMBUILD_EXECUTABLE)
            # message(STATUS "rpmbuild found at ${RPMBUILD_EXECUTABLE}; needs configuration")

            # Needs additional work (maybe?)
            set(CPACK_RPM_PACKAGE_LICENSE "${SPDX_LICENSE_TAG}")
            set(CPACK_RPM_FILE_NAME RPM-DEFAULT)
            list(APPEND CPACK_GENERATOR RPM)
        endif()
    endif()
endif()

# This must be last
include(CPack)

endif() # CSV_FORTRAN_IS_TOP_LEVEL AND CSV_FORTRAN_INSTALL
