/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"
#include "model/backend/csr/priv.hpp"

namespace backend::csr {

constexpr uint64_t misa_bit(char ext) { return 1ull << (ext - 'A'); }

constexpr uint64_t MISA = (2ull << 62) | misa_bit('I') | misa_bit('M') |
                          misa_bit('A') | misa_bit('F') | misa_bit('D') |
                          misa_bit('C') | misa_bit('S') | misa_bit('U');

constexpr uint64_t MSTATUS_WRITE = SSTATUS_WRITE | MSTATUS_MIE | MSTATUS_MPIE |
                                   MSTATUS_MPP | MSTATUS_MPRV | MSTATUS_TVM |
                                   MSTATUS_TW | MSTATUS_TSR;
// With IALIGN=16 no branch can raise an instruction address misalignment.
constexpr uint64_t MEDELEG_MASK =
    (1ull << EXC_INST_ACCESS) | (1ull << EXC_ILLEGAL) |
    (1ull << EXC_BREAKPOINT) | (1ull << EXC_LOAD_MISALIGNED) |
    (1ull << EXC_LOAD_ACCESS) | (1ull << EXC_STORE_MISALIGNED) |
    (1ull << EXC_STORE_ACCESS) | (1ull << EXC_ECALL_U) | (1ull << EXC_ECALL_S) |
    (1ull << EXC_INST_PAGE) | (1ull << EXC_LOAD_PAGE) |
    (1ull << EXC_STORE_PAGE);

constexpr uint64_t MIE_MASK =
    SIE_MASK | (1ull << MSI) | (1ull << MTI) | (1ull << MEI);

inline uint64_t read_misa(const HartState &, const CsrDesc &) { return MISA; }

inline uint64_t read_mip(const HartState &hart, const CsrDesc &) {
  return hart.mip();
}

inline void write_mstatus(HartState &hart, const CsrDesc &, CsrWrite update) {
  uint64_t old = hart.csr.mstatus;
  uint64_t value = update.apply(old);
  constexpr uint64_t RESERVED_MPP = 2ull << 11;
  if ((value & MSTATUS_MPP) == RESERVED_MPP) {
    value = (value & ~MSTATUS_MPP) | (old & MSTATUS_MPP);
  }
  hart.csr.mstatus = value;
}

} // namespace backend::csr
