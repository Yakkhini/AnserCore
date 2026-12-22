/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <autoconf.h>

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
  uint64_t value = update.apply(hart.csr.satp);
  switch (SATP::decode_mode(value)) {
  case SATPMode::BARE:
  case SATPMode::SV39:
#ifdef CONFIG_SOFT_BACKEND_SV48
  case SATPMode::SV48:
#endif
#ifdef CONFIG_SOFT_BACKEND_SV57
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
