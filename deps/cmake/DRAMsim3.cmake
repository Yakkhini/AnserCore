# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

# West owns the checkouts. Always ask the upstream build tools to check
# for changes, since a West update does not invalidate ExternalProject stamps.
if(NOT EXISTS "${repo}/DRAMsim3/CMakeLists.txt")
    message(FATAL_ERROR "Missing DRAMsim3 sources; run just deps")
endif()

include(CMakePackageConfigHelpers)
set(config_dir "lib/cmake/DRAMsim3")
configure_package_config_file(
    "${CMAKE_CURRENT_LIST_DIR}/DRAMsim3Config.cmake.in"
    "${CMAKE_CURRENT_BINARY_DIR}/DRAMsim3Config.cmake"
    INSTALL_DESTINATION "${config_dir}"
    NO_CHECK_REQUIRED_COMPONENTS_MACRO
)

ExternalProject_Add(dramsim3
    SOURCE_DIR "${repo}/DRAMsim3"
    BINARY_DIR "${CMAKE_CURRENT_BINARY_DIR}/dramsim3"
    DOWNLOAD_COMMAND ""
    UPDATE_COMMAND ""
    CMAKE_ARGS -DCOSIM=ON -DCMAKE_POLICY_VERSION_MINIMUM=3.5
    BUILD_ALWAYS ON
    BUILD_COMMAND ${CMAKE_COMMAND} --build <BINARY_DIR> --target dramsim3 --parallel ${BUILD_JOBS}
    INSTALL_COMMAND ${CMAKE_COMMAND} -E make_directory
            "${prefix}/include" "${prefix}/${config_dir}"
        COMMAND ${CMAKE_COMMAND} -E copy_if_different
            <SOURCE_DIR>/src/cosimulation.h "${prefix}/include/"
        COMMAND ${CMAKE_COMMAND} -E copy_if_different
            <BINARY_DIR>/libdramsim3.a "${prefix}/lib/"
        COMMAND ${CMAKE_COMMAND} -E copy_if_different
            "${CMAKE_CURRENT_BINARY_DIR}/DRAMsim3Config.cmake" "${prefix}/${config_dir}/"
)
