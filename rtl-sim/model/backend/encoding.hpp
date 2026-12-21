/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

namespace backend {

constexpr uint64_t EXC_INST_MISALIGNED = 0;
constexpr uint64_t EXC_INST_ACCESS = 1;
constexpr uint64_t EXC_ILLEGAL = 2;
constexpr uint64_t EXC_BREAKPOINT = 3;
constexpr uint64_t EXC_LOAD_MISALIGNED = 4;
constexpr uint64_t EXC_LOAD_ACCESS = 5;
constexpr uint64_t EXC_STORE_MISALIGNED = 6;
constexpr uint64_t EXC_STORE_ACCESS = 7;
constexpr uint64_t EXC_ECALL_U = 8;
constexpr uint64_t EXC_ECALL_S = 9;
constexpr uint64_t EXC_ECALL_M = 11;
constexpr uint64_t EXC_INST_PAGE = 12;
constexpr uint64_t EXC_LOAD_PAGE = 13;
constexpr uint64_t EXC_STORE_PAGE = 15;

constexpr uint64_t INTERRUPT = 1ull << 63;
enum Irq : unsigned { SSI = 1, MSI = 3, STI = 5, MTI = 7, SEI = 9, MEI = 11 };

constexpr uint64_t MSTATUS_SIE = 1ull << 1;
constexpr uint64_t MSTATUS_MIE = 1ull << 3;
constexpr uint64_t MSTATUS_SPIE = 1ull << 5;
constexpr uint64_t MSTATUS_MPIE = 1ull << 7;
constexpr uint64_t MSTATUS_SPP = 1ull << 8;
constexpr uint64_t MSTATUS_MPP = 3ull << 11;
constexpr uint64_t MSTATUS_FS = 3ull << 13;
constexpr uint64_t MSTATUS_FS_DIRTY = 3ull << 13;
constexpr uint64_t MSTATUS_MPRV = 1ull << 17;
constexpr uint64_t MSTATUS_SUM = 1ull << 18;
constexpr uint64_t MSTATUS_MXR = 1ull << 19;
constexpr uint64_t MSTATUS_TVM = 1ull << 20;
constexpr uint64_t MSTATUS_TW = 1ull << 21;
constexpr uint64_t MSTATUS_TSR = 1ull << 22;
constexpr uint64_t MSTATUS_UXL = 2ull << 32;
constexpr uint64_t MSTATUS_SXL = 2ull << 34;
constexpr uint64_t MSTATUS_SD = 1ull << 63;

constexpr uint64_t TVEC_MODE = 3;
constexpr uint64_t VECTORED = 1;

} // namespace backend
