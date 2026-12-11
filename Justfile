# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

set dotenv-load
set dotenv-filename := ".config"

PRJ_ROOT := env("PRJ_ROOT", justfile_directory())

BUILD_DIR := PRJ_ROOT / "out"
INSTALL_DIR := PRJ_ROOT / "install"

BUILD_JOBS := if env("CONFIG_BUILD_JOBS", "0") == "0" { num_cpus() } else { env("CONFIG_BUILD_JOBS") }

# Fetch and build dependencies under install/, then launch menuconfig
setup:
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"
    mkdir -p "{{ INSTALL_DIR }}/bin" "{{ INSTALL_DIR }}/repo" "{{ INSTALL_DIR }}/include" "{{ INSTALL_DIR }}/lib"
    if [[ ! -f .west/config ]]; then
        west init --local deps
    fi
    west update dramsim3
    cd "{{ INSTALL_DIR }}/repo/DRAMsim3"
    mkdir -p build && cd build
    cmake -DCOSIM=1 -DCMAKE_POLICY_VERSION_MINIMUM=3.5 ..
    make -j "{{ BUILD_JOBS }}"
    cp -f ../src/cosimulation.h "{{ INSTALL_DIR }}/include/cosimulation.h"
    cp -f libdramsim3.a "{{ INSTALL_DIR }}/lib/libdramsim3.a"
    cd "{{ PRJ_ROOT }}"
    just menuconfig

# Configure build and simulator options interactively (saved to .config)
menuconfig:
    menuconfig Kconfig

# Generate SystemVerilog files under out/verilog
sv:
    #!/usr/bin/env zsh
    set -e
    mill -i ansercore.run
    echo "SystemVerilog files are generated."

_compile target: sv
    #!/usr/bin/env zsh
    set -euo pipefail

    obj_dir={{ BUILD_DIR }}/verilator/{{ target }}/$CONFIG_DRAM_BACKEND
    mkdir -p "$obj_dir"

    # Zsh recursive glob (**/*) with (N) nullglob qualifier: collect matches into an array.
    vsrc=({{ BUILD_DIR }}/verilog/**/*.sv(N))
    csrc=({{ PRJ_ROOT }}/rtl-sim/**/*.cpp(N))

    verilator_flags=(
        --cc -Mdir "$obj_dir" --top-module {{ target }} --prefix VTop
        --timescale 1ns/1ns --no-timing
        --compiler "$CONFIG_SIM_COMPILER"
        -O3 --x-assign fast --x-initial fast --noassert --autoflush
        -Wno-UNUSEDSIGNAL -Wno-DECLFILENAME -Wno-UNOPTFLAT
        --trace-fst --exe -o ansercore
    )

    cxx_flags=(-g -O3 -flto -DEMU_TRACE_FST -I"{{ PRJ_ROOT }}/rtl-sim")
    ld_flags=(-flto -pthread)

    # Verilator from Nixpkgs is built with GNU tools, which causes minor
    # flag-compatibility mismatches under Clang (e.g. -Wno-subobject-linkage).
    # Because this is harmless here and Verilator notes Clang is typically ~10%
    # faster, we still keep Clang as the default toolchain and silence the
    # unknown-option warnings.
    #
    # See also:
    # - https://github.com/verilator/verilator/issues/4510
    # - https://veripool.org/guide/latest/simulating.html#benchmarking-optimization
    if [[ "$CONFIG_SIM_COMPILER" == "clang" ]]; then
        cxx_flags+=(-Wno-unknown-warning-option)
    fi
    if [[ "$CONFIG_DRAM_BACKEND" == "dramsim3" ]]; then
        cxx_flags+=(-DEMU_DRAMSIM3 -I"{{ INSTALL_DIR }}/include")
        ld_flags+=("{{ INSTALL_DIR }}/lib/libdramsim3.a")
    fi

    # Zsh arrays: $arr expands per element; "${arr[*]}" joins elements into one string for -CFLAGS/-LDFLAGS.
    verilator $verilator_flags -CFLAGS "${cxx_flags[*]}" -LDFLAGS "${ld_flags[*]}" $csrc $vsrc
    make -C "$obj_dir" -f VTop.mk -j "{{ BUILD_JOBS }}" \
        CXX="$CONFIG_SIM_CXX" LINK="$CONFIG_SIM_LINK" AR="$CONFIG_SIM_AR"
    rm -f "{{ INSTALL_DIR }}/bin/ansercore"
    cp "$obj_dir/ansercore" "{{ INSTALL_DIR }}/bin/ansercore"

# Build the AnserCore RTL simulator
compile: (_compile "AnserCore")

# Build (if needed) and run the AnserCore RTL simulator
core-sim: compile
    {{ INSTALL_DIR }}/bin/ansercore ${CONFIG_SIM_ARGS:-}

# Clean build outputs under out
clean:
    rm -rf out
