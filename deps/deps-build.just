# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

set dotenv-load
set dotenv-filename := ".config"

# Maybe define this in more clear way rather than use embedded function to
# indicate a relative path.
PRJ_ROOT := env("PRJ_ROOT", parent_directory(source_directory()))

INSTALL_DIR := PRJ_ROOT / "install"

BUILD_JOBS := if env("CONFIG_BUILD_JOBS", "0") == "0" { num_cpus() } else { env("CONFIG_BUILD_JOBS") }

# Refresh pinned sources and build dependencies
build:
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "{{ PRJ_ROOT }}"

    rm -rf .west
    west init --local --manifest-file west.yaml deps
    west update

    # DRAMsim3 is a C++ library for simulating DRAM memory systems.
    cd "{{ INSTALL_DIR }}/repo/DRAMsim3"
    mkdir -p build && cd build
    cmake -DCOSIM=1 -DCMAKE_POLICY_VERSION_MINIMUM=3.5 ..
    make -j "{{ BUILD_JOBS }}"
    cp -f ../src/cosimulation.h "{{ INSTALL_DIR }}/include/cosimulation.h"
    cp -f libdramsim3.a "{{ INSTALL_DIR }}/lib/libdramsim3.a"
    cd "{{ PRJ_ROOT }}"

    # xxx placeholder for future dependency build targets
