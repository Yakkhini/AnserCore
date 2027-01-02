/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"

namespace backend::csr {

// RV64 uses even-numbered pmpcfg CSRs.
inline unsigned pmpcfg_word(unsigned addr) { return (addr - CSR_PMPCFG0) / 2; }

inline uint64_t read_pmpcfg(const HartState &hart, const CsrDesc &csr) {
  return hart.csr.pmp.read_cfg(pmpcfg_word(csr.addr));
}

inline void write_pmpcfg(HartState &hart, const CsrDesc &csr, CsrWrite update) {
  update.effects.flush = true;
  unsigned word = pmpcfg_word(csr.addr);
  auto &pmp = hart.csr.pmp;
  pmp.write_cfg(word, update.apply(pmp.read_cfg(word)));
}

inline uint64_t read_pmpaddr(const HartState &hart, const CsrDesc &csr) {
  unsigned i = csr.addr - CSR_PMPADDR0;
  return hart.csr.pmp.read_addr(i);
}

inline void write_pmpaddr(HartState &hart, const CsrDesc &csr,
                          CsrWrite update) {
  update.effects.flush = true;
  unsigned i = csr.addr - CSR_PMPADDR0;
  hart.csr.pmp.write_addr(i, update.value, update.mask);
}

constexpr auto make_pmp_csrs() {
  std::array<CsrDesc, PMPRegisters::CFG_WORDS + CONFIG_PMP_ENTRIES> entries{};
  for (unsigned i = 0; i < PMPRegisters::CFG_WORDS; ++i) {
    entries[i] = {CSR_PMPCFG0 + i * 2, nullptr,     ALL, ALL,
                  read_pmpcfg,         write_pmpcfg};
  }
  for (unsigned i = 0; i < CONFIG_PMP_ENTRIES; ++i) {
    entries[PMPRegisters::CFG_WORDS + i] = {
        CSR_PMPADDR0 + i, nullptr, ALL, ALL, read_pmpaddr, write_pmpaddr};
  }
  return entries;
}

} // namespace backend::csr
