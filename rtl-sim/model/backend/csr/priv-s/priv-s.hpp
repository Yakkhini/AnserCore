/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>

#include "model/backend/csr/internal.hpp"
#include "model/backend/csr/priv.hpp"

namespace backend::csr {

inline uint64_t read_sie(const HartState &hart, const CsrDesc &) {
  return hart.csr.mie & hart.csr.mideleg;
}

inline uint64_t read_sip(const HartState &hart, const CsrDesc &) {
  return hart.mip() & hart.csr.mideleg;
}

inline void write_delegated(HartState &hart, const CsrDesc &csr,
                            CsrWrite update) {
  auto &slot = hart.csr.*csr.field;
  update.mask &= hart.csr.mideleg;
  slot = update.apply(slot);
}

inline bool satp_accessible(const HartState &hart, const CsrDesc &) {
  return hart.priv != 1 || !(hart.csr.mstatus & MSTATUS_TVM);
}

inline void write_satp(HartState &hart, const CsrDesc &, CsrWrite update) {
  // satp.PPN only implements the physical page number bits.
  constexpr uint64_t PPN_MASK = (1ull << (CONFIG_PA_BITS - 12)) - 1;
  constexpr uint64_t MODE_ASID = ALL << 44;
  uint64_t value = update.apply(hart.csr.satp) & (MODE_ASID | PPN_MASK);
  switch (SATP::decode_mode(value)) {
  case SATPMode::BARE:
  case SATPMode::SV39:
#if CONFIG_SV_MODE >= 48
  case SATPMode::SV48:
#endif
#if CONFIG_SV_MODE >= 57
  case SATPMode::SV57:
#endif
    update.effects.flush = value != hart.csr.satp;
    hart.csr.satp = value;
    break;
  default:
    // An unsupported MODE ignores the whole write, including ASID and PPN.
    break;
  }
}

} // namespace backend::csr
