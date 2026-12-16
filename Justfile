# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

set dotenv-load
set dotenv-filename := ".config"

PRJ_ROOT := env("PRJ_ROOT", justfile_directory())

BUILD_DIR := PRJ_ROOT / "out"
INSTALL_DIR := PRJ_ROOT / "install"

BUILD_JOBS := if env("CONFIG_BUILD_JOBS", "0") == "0" { num_cpus() } else { env("CONFIG_BUILD_JOBS") }

# Configure first, then reload .config for the dependency build
setup: menuconfig
    just deps

# Refresh pinned sources and build the selected libraries
deps: _fetch _build-deps

_fetch:
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"
    if [[ ! -f .west/config ]]; then
        west init --local deps
    fi
    west update

_build-deps:
    cmake -S deps -B "{{ BUILD_DIR }}/deps" -G Ninja \
        -DCMAKE_INSTALL_PREFIX="{{ INSTALL_DIR }}" -DBUILD_JOBS="{{ BUILD_JOBS }}"
    # Each upstream build uses the full job budget.
    cmake --build "{{ BUILD_DIR }}/deps" --parallel 1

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
sim-build: _build-deps
    #!/usr/bin/env zsh
    set -euo pipefail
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
