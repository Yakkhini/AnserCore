# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
#
# SPDX-License-Identifier: MulanPSL-2.0

# Refresh pinned sources and build dependencies
build:
    #!/usr/bin/env zsh
    set -euo pipefail
    cd "$PRJ_ROOT"
    mkdir -p "$INSTALL_DIR/repo" "$INSTALL_DIR/include" "$INSTALL_DIR/lib"

    rm -rf .west
    west init --local --manifest-file west.yaml deps
    west update

    # DRAMsim3 is a C++ library for simulating DRAM memory systems.
    cd "$INSTALL_DIR/repo/DRAMsim3"
    mkdir -p build && cd build
    cmake -DCOSIM=1 -DCMAKE_POLICY_VERSION_MINIMUM=3.5 ..
    make -j "$BUILD_JOBS"
    cp -f ../src/cosimulation.h "$INSTALL_DIR/include/cosimulation.h"
    cp -f libdramsim3.a "$INSTALL_DIR/lib/libdramsim3.a"
    cd "$PRJ_ROOT"

    # xxx placeholder for future dependency build targets
