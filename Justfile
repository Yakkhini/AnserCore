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

# Build the simulator using existing RTL (after just sv)
sim-build:
    #!/usr/bin/env zsh
    set -euo pipefail
    if [[ ! -f "{{ PRJ_ROOT }}/.config" ]]; then
        echo "Missing .config; run \`just menuconfig\` first" >&2
        exit 1
    fi
    build="{{ BUILD_DIR }}/sim/$CONFIG_SIM_COMPILER"
    cmake -S "{{ PRJ_ROOT }}/rtl-sim" -B "$build" -G Ninja -DCMAKE_CXX_COMPILER="$CONFIG_SIM_CXX"
    cmake --build "$build" --parallel "{{ BUILD_JOBS }}"
    mkdir -p "{{ INSTALL_DIR }}/bin"
    cmake -E copy_if_different "$build/ansercore" "{{ INSTALL_DIR }}/bin/ansercore"

# Generate RTL and build the AnserCore simulator
compile: sv sim-build

# Build (if needed) and run the AnserCore RTL simulator
core-sim: compile
    {{ INSTALL_DIR }}/bin/ansercore ${CONFIG_SIM_ARGS:-}

# Clean build outputs under out
clean:
    rm -rf out
