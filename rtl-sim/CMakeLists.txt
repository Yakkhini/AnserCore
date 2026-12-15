# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

cmake_minimum_required(VERSION 3.20)
if(POLICY CMP0144)
  cmake_policy(SET CMP0144 NEW)
endif()

project(AnserCoreSim LANGUAGES CXX)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE RelWithDebInfo CACHE STRING "Build type" FORCE)
endif()
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

get_filename_component(ANSERCORE_ROOT "${CMAKE_CURRENT_SOURCE_DIR}/.." ABSOLUTE)
set(ANSERCORE_INSTALL_DIR "${ANSERCORE_ROOT}/install")
set(ANSERCORE_RTL_DIR "${ANSERCORE_ROOT}/out/verilog")

list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")
include(CheckIPOSupported)
include(extensions)
include(kconfig)

import_kconfig("${ANSERCORE_ROOT}/.config")
include(deps)

find_package(Threads REQUIRED)
check_ipo_supported(RESULT ANSERCORE_HAS_IPO OUTPUT _ipo_error)
if(NOT ANSERCORE_HAS_IPO)
  message(WARNING "IPO/LTO disabled: ${_ipo_error}")
endif()
unset(_ipo_error)

# Engine-agnostic simulator core library.
add_library(rtlsim STATIC)
target_include_directories(rtlsim PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_compile_features(rtlsim PUBLIC cxx_std_17)
target_link_libraries(rtlsim PRIVATE Threads::Threads)
set_target_properties(rtlsim PROPERTIES
  INTERPROCEDURAL_OPTIMIZATION "${ANSERCORE_HAS_IPO}"
)

add_subdirectory(session)
add_subdirectory(service)
add_subdirectory(platform/verilator)
