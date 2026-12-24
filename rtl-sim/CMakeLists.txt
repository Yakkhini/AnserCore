# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

cmake_minimum_required(VERSION 3.20)
project(AnserCoreSim LANGUAGES CXX)

set(root "${CMAKE_CURRENT_SOURCE_DIR}/..")
set(out "${root}/out")
set(deps "${root}/install")
include("${root}/cmake/Kconfig.cmake")
find_package(Threads REQUIRED)

file(GLOB_RECURSE common CONFIGURE_DEPENDS
    service/*.cpp session/*.cpp model/*.cpp)
if(NOT CONFIG_SOFT_BACKEND)
    list(FILTER common EXCLUDE REGEX "/model/backend/")
endif()
if(NOT CONFIG_DIFFTEST_RVISS)
    list(FILTER common EXCLUDE REGEX "/service/difftest/")
endif()
add_library(rtlsim STATIC ${common})
target_include_directories(rtlsim PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}" "${out}/include")
target_compile_features(rtlsim PUBLIC cxx_std_17)
target_compile_options(rtlsim PRIVATE -g -O3)
set_property(TARGET rtlsim PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
target_link_libraries(rtlsim PRIVATE Threads::Threads ${CMAKE_DL_LIBS})

if(CONFIG_DIFFTEST_RVISS)
    if(NOT EXISTS "${deps}/include/rviss/autoconf.h" OR
       NOT EXISTS "${deps}/include/rviss/cpu/step.h" OR
       NOT EXISTS "${deps}/lib/librviss_core.a")
        message(FATAL_ERROR "Missing RVISS; run just deps build")
    endif()
    # Only the adapter sees RVISS headers, including its own autoconf.h.
    set_source_files_properties(service/difftest/ref/rviss.cpp PROPERTIES
        INCLUDE_DIRECTORIES "${out}/include;${deps}/include;${deps}/include/rviss")
    target_link_libraries(rtlsim PRIVATE "${deps}/lib/librviss_core.a" m)
endif()

if(CONFIG_SOFT_BACKEND)
    if(NOT EXISTS "${deps}/include/softfloat/softfloat.h" OR
       NOT EXISTS "${deps}/lib/libsoftfloat.a")
        message(FATAL_ERROR "Missing SoftFloat; run just deps build")
    endif()
    target_include_directories(rtlsim SYSTEM PRIVATE "${deps}/include/softfloat")
    target_link_libraries(rtlsim PRIVATE "${deps}/lib/libsoftfloat.a")
endif()

if(CONFIG_DRAM_BACKEND_DRAMSIM3)
    target_include_directories(rtlsim PRIVATE "${deps}/include")
    target_link_libraries(rtlsim PRIVATE "${deps}/lib/libdramsim3.a")
endif()

add_subdirectory(platform/verilator)
