# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

cmake_minimum_required(VERSION 3.20)
project(AnserCoreSim LANGUAGES CXX)

set(root "${CMAKE_CURRENT_SOURCE_DIR}/..")
set(deps "${root}/install")
include("${root}/cmake/Kconfig.cmake")
find_package(Threads REQUIRED)

file(GLOB_RECURSE common CONFIGURE_DEPENDS
    service/*.cpp session/*.cpp model/*.cpp)
add_library(rtlsim STATIC ${common})
target_include_directories(rtlsim PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_compile_features(rtlsim PUBLIC cxx_std_17)
target_compile_options(rtlsim PRIVATE -g -O3)
set_property(TARGET rtlsim PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
target_link_libraries(rtlsim PRIVATE Threads::Threads ${CMAKE_DL_LIBS})

if(CONFIG_DRAM_BACKEND STREQUAL "dramsim3")
    target_compile_definitions(rtlsim PUBLIC EMU_DRAMSIM3)
    target_include_directories(rtlsim PRIVATE "${deps}/include")
    target_link_libraries(rtlsim PRIVATE "${deps}/lib/libdramsim3.a")
elseif(NOT CONFIG_DRAM_BACKEND STREQUAL "simple")
    message(FATAL_ERROR "Invalid DRAM backend; check just menuconfig")
endif()

add_subdirectory(platform/verilator)
