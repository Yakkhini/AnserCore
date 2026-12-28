/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"
#include "model/backend/csr/priv.hpp"
#include "soc.hpp"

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
  auto mode = SATP::decode_mode(value);
  bool supported = mode == SATPMode::BARE || mode == SATPMode::SV39 ||
                   (mode == SATPMode::SV48 && DUTParams::MAX_VA_BITS >= 48) ||
                   (mode == SATPMode::SV57 && DUTParams::MAX_VA_BITS >= 57);
  // An unsupported MODE ignores the whole write, including ASID and PPN.
  if (!supported)
    return;
  update.effects.flush = value != hart.csr.satp;
  hart.csr.satp = value;
}

} // namespace backend::csr
