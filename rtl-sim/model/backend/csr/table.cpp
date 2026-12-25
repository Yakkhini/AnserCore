/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/csr/internal.hpp"

#include "model/backend/csr/counters/counters.hpp"
#include "model/backend/csr/f/f.hpp"
#include "model/backend/csr/pmp/pmp.hpp"
#include "model/backend/csr/priv-m/priv-m.hpp"
#include "model/backend/csr/priv-s/priv-s.hpp"

#include <array>

namespace backend::csr {

constexpr unsigned ADDRESS_COUNT = 1u << 12;

// Ordinary CSRs need only an address and a field. Add masks and callbacks for
// restricted fields, aliases, dynamic permissions, or device reads.
constexpr CsrDesc CSRS[] = {
#define CSR(id, addr, ...) {CSR_##id, __VA_ARGS__},
#define STATE_CSR(id, addr, member, ...) CSR(id, addr, __VA_ARGS__)
#include "all.def"
#undef STATE_CSR
#undef CSR
};

constexpr auto PMP_CSRS = make_pmp_csrs();
// Firmware probes the full RV64 PMP and machine counter CSR ranges.
// Unimplemented entries read zero and ignore writes, with no backing state.
constexpr CsrDesc RAZ_WI{0};
constexpr auto CSR_MAP = [] {
  std::array<const CsrDesc *, ADDRESS_COUNT> map{};
  auto add = [&](const CsrDesc &csr) {
    if (map[csr.addr])
      throw "duplicate CSR address";
    map[csr.addr] = &csr;
  };
  for (const auto &csr : CSRS)
    add(csr);
  for (const auto &csr : PMP_CSRS)
    add(csr);
  for (unsigned i = PMP_ADDR_WORDS; i < 64; ++i)
    map[CSR_PMPADDR0 + i] = &RAZ_WI;
  for (unsigned i = PMP_CFG_WORDS; i < 8; ++i)
    map[CSR_PMPCFG0 + 2 * i] = &RAZ_WI;
  for (unsigned i = 3; i < 32; ++i) {
    if (!map[CSR_MCYCLE + i])
      map[CSR_MCYCLE + i] = &RAZ_WI; // mhpmcounter
    if (!map[CSR_MCOUNTINHIBIT + i])
      map[CSR_MCOUNTINHIBIT + i] = &RAZ_WI; // mhpmevent
  }
  return map;
}();

const CsrDesc *lookup(unsigned addr) {
  return addr < CSR_MAP.size() ? CSR_MAP[addr] : nullptr;
}

} // namespace backend::csr

namespace backend {

void csr_init(HartState &hart) {
  for (const auto &csr : csr::CSRS) {
    if (csr.reset_value)
      hart.csr.*csr.field = csr.reset_value;
  }
}

void snapshot_csrs(const HartState &hart, IsaState &state) {
#define CSR(id, addr, ...)
#define STATE_CSR(id, addr, member, ...)                                       \
  state.member = csr::CSR_MAP[CSR_##id]->read_value(hart);
#include "all.def"
#undef STATE_CSR
#undef CSR
  for (unsigned i = 0; i < state.pmpcfg.size(); ++i)
    state.pmpcfg[i] = hart.csr.pmp.read_cfg(i);
  for (unsigned i = 0; i < state.pmpaddr.size(); ++i)
    state.pmpaddr[i] = hart.csr.pmp.read_addr(i);
}

} // namespace backend
