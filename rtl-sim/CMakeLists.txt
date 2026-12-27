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
list(FILTER common EXCLUDE REGEX "/service/difftest/")
add_library(rtlsim STATIC ${common})
target_include_directories(rtlsim PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}" "${out}/include")
target_compile_features(rtlsim PUBLIC cxx_std_17)
target_compile_options(rtlsim PRIVATE -g -O3)
set_property(TARGET rtlsim PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
target_link_libraries(rtlsim PRIVATE Threads::Threads ${CMAKE_DL_LIBS})

if(CONFIG_SOFT_BACKEND OR CONFIG_REF_RVISS)
    if(NOT EXISTS "${deps}/include/softfloat/softfloat.h" OR
       NOT EXISTS "${deps}/lib/libsoftfloat.a")
        message(FATAL_ERROR "Missing SoftFloat; run just deps build")
    endif()
    add_library(softfloat STATIC IMPORTED)
    set_target_properties(softfloat PROPERTIES
        IMPORTED_LOCATION "${deps}/lib/libsoftfloat.a"
        INTERFACE_INCLUDE_DIRECTORIES "${deps}/include/softfloat")
endif()

if(CONFIG_SOFT_BACKEND)
    target_link_libraries(rtlsim PRIVATE softfloat)
endif()

if(CONFIG_DIFFTEST)
    add_library(difftest STATIC
        service/difftest/difftest.cpp
        service/difftest/comparator.cpp)
    target_include_directories(difftest PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
    target_compile_features(difftest PRIVATE cxx_std_17)
    target_compile_options(difftest PRIVATE -g -O3)
    set_property(TARGET difftest PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
    target_link_libraries(rtlsim PRIVATE difftest)
endif()

if(CONFIG_REF_RVISS)
    if(NOT EXISTS "${deps}/include/rviss/autoconf.h" OR
       NOT EXISTS "${deps}/include/rviss/cpu/step.h" OR
       NOT EXISTS "${deps}/lib/librviss_core.a")
        message(FATAL_ERROR "Missing RVISS; run just deps build")
    endif()
    add_library(rviss_core STATIC IMPORTED)
    set_target_properties(rviss_core PROPERTIES
        IMPORTED_LOCATION "${deps}/lib/librviss_core.a")
    target_link_libraries(rviss_core INTERFACE softfloat m)

    target_sources(difftest PRIVATE service/difftest/ref/rviss.cpp)
    # Only the adapter sees RVISS headers, including its own autoconf.h.
    set_source_files_properties(service/difftest/ref/rviss.cpp PROPERTIES
        INCLUDE_DIRECTORIES "${deps}/include;${deps}/include/rviss")
    target_link_libraries(difftest PRIVATE rviss_core)
endif()

if(CONFIG_DRAM_BACKEND_DRAMSIM3)
    target_include_directories(rtlsim PRIVATE "${deps}/include")
    target_link_libraries(rtlsim PRIVATE "${deps}/lib/libdramsim3.a")
endif()

add_subdirectory(platform/verilator)
