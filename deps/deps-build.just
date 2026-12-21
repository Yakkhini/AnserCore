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
    west update dramsim3

    # DRAMsim3 is a C++ library for simulating DRAM memory systems.
    cd "$INSTALL_DIR/repo/DRAMsim3"
    mkdir -p build && cd build
    cmake -DCOSIM=1 -DCMAKE_POLICY_VERSION_MINIMUM=3.5 ..
    make -j "$BUILD_JOBS"
    cp -f ../src/cosimulation.h "$INSTALL_DIR/include/cosimulation.h"
    cp -f libdramsim3.a "$INSTALL_DIR/lib/libdramsim3.a"
    cd "$PRJ_ROOT"

    if [[ "${CONFIG_SOFT_BACKEND:-n}" == y ]]; then
        west update softfloat
        softfloat="$INSTALL_DIR/repo/berkeley-softfloat-3"
        build="$softfloat/build/Linux-x86_64-GCC"
        make -C "$build" -j "$BUILD_JOBS" SPECIALIZE_TYPE=RISCV
        mkdir -p "$INSTALL_DIR/include/softfloat"
        cp -f "$softfloat"/source/include/{softfloat,softfloat_types}.h "$INSTALL_DIR/include/softfloat/"
        cp -f "$build/softfloat.a" "$INSTALL_DIR/lib/libsoftfloat.a"
    fi
