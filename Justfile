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

# Configure hardware, build and simulator options interactively (saved to .config)
menuconfig:
    menuconfig Kconfig
    test -f .config
    just _config

# Resolve defaults and hidden settings once for both consumers.
_config:
    @mkdir -p "{{ BUILD_DIR }}/include/ansercore"
    @genconfig --config-out "{{ BUILD_DIR }}/config" --header-path "{{ BUILD_DIR }}/include/ansercore/autoconf.h"
    @grep -E '^CONFIG_(SOFT_BACKEND|SV_MODE|PA_BITS|PMP_ENTRIES|CACHELINE_BYTES|SOC_RAM_BASE|SOC_RESET_PC)=' "{{ BUILD_DIR }}/config" > "{{ BUILD_DIR }}/rtl.config"

# Generate the selected simulation top and the synthesis RTL
sv: _config
    mill -i ansercore.run
    @cp "{{ BUILD_DIR }}/rtl.config" "{{ BUILD_DIR }}/generated-rtl.config"

# Build the simulator using existing RTL (after just sv)
sim-build: _config
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"
    test -f .config
    if ! cmp -s "{{ BUILD_DIR }}/rtl.config" "{{ BUILD_DIR }}/generated-rtl.config"; then
        echo "Missing RTL or changed hardware settings; run just sv first." >&2
        exit 1
    fi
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
