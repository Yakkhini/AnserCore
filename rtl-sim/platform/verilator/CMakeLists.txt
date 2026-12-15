# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

set(rtl "${root}/out/verilog")
if(NOT EXISTS "${rtl}/AnserCore.sv")
    message(FATAL_ERROR "Missing AnserCore.sv; run just sv first")
endif()
execute_process(COMMAND verilator --getenv VERILATOR_ROOT
    OUTPUT_VARIABLE verilator_root OUTPUT_STRIP_TRAILING_WHITESPACE
    COMMAND_ERROR_IS_FATAL ANY)
find_package(verilator CONFIG REQUIRED HINTS "${verilator_root}")

file(GLOB_RECURSE dpi CONFIGURE_DEPENDS "${PROJECT_SOURCE_DIR}/dpi_c/*.cpp")
add_executable(ansercore verilator.cpp "${PROJECT_SOURCE_DIR}/main.cpp" ${dpi})
set_target_properties(ansercore PROPERTIES
    RUNTIME_OUTPUT_DIRECTORY "${PROJECT_BINARY_DIR}"
    INTERPROCEDURAL_OPTIMIZATION TRUE)
target_link_libraries(ansercore PRIVATE rtlsim)
target_compile_options(ansercore PRIVATE -g -O3
    $<$<CXX_COMPILER_ID:Clang>:-Wno-unknown-warning-option>)
target_compile_definitions(ansercore PRIVATE EMU_TRACE_FST)

file(GLOB_RECURSE sv CONFIGURE_DEPENDS "${rtl}/*.sv")
verilate(ansercore
    SOURCES ${sv}
    TOP_MODULE AnserCore PREFIX VTop TRACE_FST
    VERILATOR_ARGS --timescale 1ns/1ns --no-timing
        -O3 --x-assign fast --x-initial fast --noassert --autoflush
        -Wno-UNUSEDSIGNAL -Wno-DECLFILENAME -Wno-UNOPTFLAT)
