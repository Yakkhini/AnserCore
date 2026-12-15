# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

if(NOT EXISTS "${ANSERCORE_RTL_DIR}/AnserCore.sv")
  message(FATAL_ERROR "Missing AnserCore.sv; run `just sv` first")
endif()

# Prefer explicit VERILATOR_ROOT if set; fall back to querying verilator (e.g. Nix).
set(_verilator_hints "$ENV{VERILATOR_ROOT}" "${VERILATOR_ROOT}")
if(NOT _verilator_hints)
  execute_process(
    COMMAND verilator --getenv VERILATOR_ROOT
    OUTPUT_VARIABLE _verilator_hints
    OUTPUT_STRIP_TRAILING_WHITESPACE
    COMMAND_ERROR_IS_FATAL ANY
  )
endif()

# Point VERILATOR_BIN to bin/verilator_bin directly to avoid the Verilator 5.048
# share/verilator/bin/verilator_bin trampoline that breaks --skip-identical.
find_program(VERILATOR_BIN NAMES verilator_bin REQUIRED)
find_package(verilator CONFIG REQUIRED HINTS ${_verilator_hints})
unset(_verilator_hints)

add_executable(ansercore
  verilator.cpp
  "${PROJECT_SOURCE_DIR}/main.cpp"
  "${PROJECT_SOURCE_DIR}/dpi_c/dpi.cpp"
  "${PROJECT_SOURCE_DIR}/dpi_c/memory/dpi_memory.cpp"
  "${PROJECT_SOURCE_DIR}/dpi_c/soft_mmu/mmu.cpp"
)

set_target_properties(ansercore PROPERTIES
  RUNTIME_OUTPUT_DIRECTORY "${PROJECT_BINARY_DIR}"
  INTERPROCEDURAL_OPTIMIZATION "${ANSERCORE_HAS_IPO}"
)
target_link_libraries(ansercore PRIVATE rtlsim)
target_compile_definitions(ansercore PRIVATE EMU_TRACE_FST)

# Verilator from Nixpkgs is built with GNU tools, which passes flags Clang does
# not recognize (e.g. -Wno-subobject-linkage); see verilator/verilator#4510.
target_compile_options(ansercore PRIVATE
  $<$<CXX_COMPILER_ID:Clang>:-Wno-unknown-warning-option>
)

file(GLOB_RECURSE _sv_sources CONFIGURE_DEPENDS "${ANSERCORE_RTL_DIR}/*.sv")
verilate(ansercore
  SOURCES ${_sv_sources}
  TOP_MODULE AnserCore
  PREFIX VTop
  TRACE_FST
  OPT_FAST "-O3"
  OPT_SLOW "-O1"
  VERILATOR_ARGS
    --timescale 1ns/1ns
    --no-timing
    -O3
    --x-assign fast
    --x-initial fast
    --noassert
    --autoflush
    -Wno-UNUSEDSIGNAL
    -Wno-DECLFILENAME
    -Wno-UNOPTFLAT
)
unset(_sv_sources)
