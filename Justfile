# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

set dotenv-load
set dotenv-filename := ".config"

# Export all variables to the environment for use in sub mods and recipes
set export

PRJ_ROOT := env("PRJ_ROOT", justfile_directory())

BUILD_DIR := PRJ_ROOT / "out"
INSTALL_DIR := PRJ_ROOT / "install"

BUILD_JOBS := if env("CONFIG_BUILD_JOBS", "0") == "0" { num_cpus() } else { env("CONFIG_BUILD_JOBS") }

# Refresh pinned sources and build dependencies
mod deps 'deps/deps-build.just'

# Configure first, then reload .config for the dependency build
setup: menuconfig
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"
    mkdir -p "{{ INSTALL_DIR }}/bin" "{{ INSTALL_DIR }}/repo" "{{ INSTALL_DIR }}/include" "{{ INSTALL_DIR }}/lib"
    just deps build

# Configure build and simulator options interactively (saved to .config)
menuconfig:
    menuconfig Kconfig
    test -f .config
    just _config

# Resolve the same simulator settings for CMake and C++.
_config:
    @mkdir -p "{{ BUILD_DIR }}/include/ansercore"
    @genconfig --config-out "{{ BUILD_DIR }}/config" --header-path "{{ BUILD_DIR }}/include/ansercore/autoconf.h"

# Generate the selected simulation top and the synthesis RTL
sv:
    #!/usr/bin/env zsh
    set -e
    args=()
    if [[ "${CONFIG_SOFT_BACKEND:-n}" == y ]]; then
        args+=(--soft-backend)
    fi
    mill -i ansercore.run "${args[@]}"
    echo "SystemVerilog files are generated."

# Build the simulator using existing RTL (after just sv)
sim-build: _config
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"
    test -f .config
    build="{{ BUILD_DIR }}/sim/$CONFIG_SIM_COMPILER"
    cmake -S "{{ PRJ_ROOT }}/rtl-sim" -B "$build" -G Ninja \
        -DCMAKE_CXX_COMPILER="$CONFIG_SIM_CXX" -DCMAKE_EXPORT_COMPILE_COMMANDS=ON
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
