/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"

namespace backend::csr {

constexpr unsigned PMP_CFG_WORDS = MMUParams::PMP_ENTRIES / 8;
constexpr unsigned PMP_ADDR_WORDS = MMUParams::PMP_ENTRIES;

constexpr unsigned CFG_PER_WORD = sizeof(uint64_t);

inline unsigned first_pmpcfg(unsigned addr) {
  return (addr - CSR_PMPCFG0) / 2 * CFG_PER_WORD;
}

inline uint64_t read_pmpcfg(const HartState &hart, const CsrDesc &csr) {
  return hart.csr.pmp_word(first_pmpcfg(csr.addr) / CFG_PER_WORD);
}

inline void write_pmpcfg(HartState &hart, const CsrDesc &csr, CsrWrite update) {
  update.effects.flush = true;
  unsigned first = first_pmpcfg(csr.addr);
  uint64_t word = update.apply(hart.csr.pmp_word(first / CFG_PER_WORD));
  for (unsigned i = 0; i < CFG_PER_WORD; ++i) {
    auto &cfg = hart.csr.pmp.cfg[first + i];
    if (cfg.locked())
      continue;
    cfg = PMPConfig(word >> (8 * i));
  }
}

inline uint64_t read_pmpaddr(const HartState &hart, const CsrDesc &csr) {
  unsigned i = csr.addr - CSR_PMPADDR0;
  return hart.csr.pmp.read_addr(i);
}

inline void write_pmpaddr(HartState &hart, const CsrDesc &csr,
                          CsrWrite update) {
  update.effects.flush = true;
  unsigned i = csr.addr - CSR_PMPADDR0;
  auto &pmp = hart.csr.pmp;
  const auto &cfg = pmp.cfg;
  if (cfg[i].locked())
    return;
  // A locked TOR entry also locks the address that supplies its lower bound.
  if (i + 1 < cfg.size() && cfg[i + 1].locked() &&
      cfg[i + 1].match() == PMPMatch::TOR) {
    return;
  }
  pmp.addr[i] = update.apply(pmp.addr[i]);
}

constexpr auto make_pmp_csrs() {
  std::array<CsrDesc, PMP_CFG_WORDS + PMP_ADDR_WORDS> entries{};
  for (unsigned i = 0; i < PMP_CFG_WORDS; ++i) {
    entries[i] = {CSR_PMPCFG0 + i * 2, nullptr,     ALL, ALL,
                  read_pmpcfg,         write_pmpcfg};
  }
  for (unsigned i = 0; i < PMP_ADDR_WORDS; ++i) {
    entries[PMP_CFG_WORDS + i] = {
        CSR_PMPADDR0 + i, nullptr,      ALL,
        PMP::ADDR_MASK,   read_pmpaddr, write_pmpaddr};
  }
  return entries;
}

} // namespace backend::csr
