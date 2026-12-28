# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

MBMB_BENCH_DIR := source_directory()
MBMB_PRJ_ROOT := parent_directory(MBMB_BENCH_DIR)
MBMB_RTL_DIR := MBMB_PRJ_ROOT / "out" / "mem-rtl"
MBMB_BUILD_DIR := MBMB_PRJ_ROOT / "out" / "mbmb"

# Build and run the mem-block-mini-bench load tests
run *args: build
    cd "{{ MBMB_PRJ_ROOT }}" && "{{ MBMB_BUILD_DIR }}/VMemBlock" {{ args }}

# Generate MemBlock SystemVerilog under out/mem-rtl
sv:
    cd "{{ MBMB_PRJ_ROOT }}" && mill -i ansercore.run

# Verilate and build the mem-block-mini-bench executable
build:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ ! -f "{{ MBMB_RTL_DIR }}/MemBlock.sv" ]; then
        cd "{{ MBMB_PRJ_ROOT }}" && mill -i ansercore.run
    fi
    mkdir -p "{{ MBMB_BUILD_DIR }}"
    verilator --cc --exe --build \
        -j 0 \
        --top-module MemBlock \
        --prefix VMemBlock \
        --Mdir "{{ MBMB_BUILD_DIR }}/obj_dir" \
        -o "{{ MBMB_BUILD_DIR }}/VMemBlock" \
        --trace-fst \
        --timescale 1ns/1ns \
        --no-timing \
        --x-assign fast \
        --x-initial fast \
        -Wno-UNUSEDSIGNAL \
        -Wno-DECLFILENAME \
        -Wno-UNOPTFLAT \
        -Wno-WIDTH \
        -CFLAGS "-std=c++20 -O2 -I{{ MBMB_BENCH_DIR }}" \
        -I"{{ MBMB_RTL_DIR }}" \
        -f "{{ MBMB_RTL_DIR }}/filelist.f" \
        "{{ MBMB_BENCH_DIR }}/main.cpp" \
        "{{ MBMB_BENCH_DIR }}/simulation.cpp" \
        "{{ MBMB_BENCH_DIR }}/trace_generator.cpp"

# Clean mem-block-mini-bench build artifacts
clean:
    rm -rf "{{ MBMB_BUILD_DIR }}"
