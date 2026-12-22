/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"
#include "model/backend/encoding.hpp"

namespace backend::csr {

constexpr uint64_t EPC_MASK = ~uint64_t{1};

constexpr uint64_t SSTATUS_WRITE = MSTATUS_SIE | MSTATUS_SPIE | MSTATUS_SPP |
                                   MSTATUS_FS | MSTATUS_SUM | MSTATUS_MXR;

constexpr uint64_t SIE_MASK = (1ull << SSI) | (1ull << STI) | (1ull << SEI);

inline uint64_t read_status(const HartState &hart, const CsrDesc &) {
  return hart.csr.status();
}

inline void write_tvec(HartState &hart, const CsrDesc &csr, CsrWrite update) {
  auto &slot = hart.csr.*csr.field;
  uint64_t value = update.apply(slot);
  if ((value & TVEC_MODE) > VECTORED)
    value = (value & ~TVEC_MODE) | (slot & TVEC_MODE);
  slot = value;
}

} // namespace backend::csr
