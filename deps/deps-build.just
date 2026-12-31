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
    rm -rf build && mkdir build && cd build
    cmake -DCOSIM=1 -DCMAKE_POLICY_VERSION_MINIMUM=3.5 ..
    make -j "$BUILD_JOBS"
    cp -f ../src/cosimulation.h "$INSTALL_DIR/include/cosimulation.h"
    cp -f libdramsim3.a "$INSTALL_DIR/lib/libdramsim3.a"
    cd "$PRJ_ROOT"

    # Berkeley SoftFloat is a software implementation of binary floating-point that conforms to the
    # IEEE Standard for Floating-Point Arithmetic. It is used in our functional model.
    softfloat="$INSTALL_DIR/repo/berkeley-softfloat-3"
    build="$softfloat/build/Linux-x86_64-GCC"
    make -C "$build" clean
    # Keep the upstream optimization flags. DPI shared objects need PIC, and
    # concurrent evaluators must not share rounding mode or exception flags.
    make -C "$build" -j "$BUILD_JOBS" SPECIALIZE_TYPE=RISCV -f Makefile -f - \
        <<< 'SOFTFLOAT_OPTS += -fPIC -DTHREAD_LOCAL=_Thread_local'
    mkdir -p "$INSTALL_DIR/include/softfloat" "$INSTALL_DIR/share/ansercore"
    cp -f "$softfloat"/source/include/{softfloat,softfloat_types}.h "$INSTALL_DIR/include/softfloat/"
    cp -f "$build/softfloat.a" "$INSTALL_DIR/lib/libsoftfloat.a"
    cp -f "$softfloat/COPYING.txt" "$INSTALL_DIR/share/ansercore/SoftFloat-LICENSE"

    # xxx placeholder for future dependency build targets. Adhere following rules when adding new dependencies:
    #
    #   - A brief description of the dependency should be added in the comment above the build commands.
    #   - Clean build artifacts before building the dependency to avoid stale files.
    #   - Place the built libraries and headers under $INSTALL_DIR/lib and $INSTALL_DIR/include respectively.
