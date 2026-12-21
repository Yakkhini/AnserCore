/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"

namespace backend::csr {

constexpr uint64_t CYCLE_BIT = 1u << 0;
constexpr uint64_t TIME_BIT = 1u << 1;
constexpr uint64_t INSTRET_BIT = 1u << 2;
constexpr uint64_t COUNTER_MASK = CYCLE_BIT | TIME_BIT | INSTRET_BIT;
constexpr uint64_t INHIBIT_MASK = CYCLE_BIT | INSTRET_BIT;

inline void write_cycle(HartState &hart, const CsrDesc &, CsrWrite update) {
  hart.csr.mcycle = update.apply(hart.csr.mcycle);
  update.effects.wrote_cycle = true;
}

inline void write_instret(HartState &hart, const CsrDesc &, CsrWrite update) {
  hart.csr.minstret = update.apply(hart.csr.minstret);
  update.effects.wrote_instret = true;
}

inline bool counter_accessible(const HartState &hart, const CsrDesc &csr) {
  if (hart.priv == 3)
    return true;
  uint64_t bit = 1ull << (csr.addr - CSR_CYCLE);
  return (hart.csr.mcounteren & bit) &&
         (hart.priv != 0 || (hart.csr.scounteren & bit));
}

inline uint64_t read_time(const HartState &hart, const CsrDesc &) {
  return hart.inputs.time;
}

} // namespace backend::csr
