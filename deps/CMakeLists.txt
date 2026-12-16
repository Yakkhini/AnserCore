# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

cmake_minimum_required(VERSION 3.20)
project(AnserCoreDeps LANGUAGES NONE)

set(root "${CMAKE_CURRENT_SOURCE_DIR}/..")
include("${root}/cmake/Kconfig.cmake")
include(ExternalProject)
set(BUILD_JOBS 1 CACHE STRING "Parallel jobs per upstream build")
set(repo "${root}/third_party")
set(prefix "${CMAKE_INSTALL_PREFIX}")

if(CONFIG_DRAM_BACKEND STREQUAL "dramsim3")
    include(cmake/DRAMsim3.cmake)
elseif(NOT CONFIG_DRAM_BACKEND STREQUAL "simple")
    message(FATAL_ERROR "Invalid DRAM backend; check just menuconfig")
endif()
