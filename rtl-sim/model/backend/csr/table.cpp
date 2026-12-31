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
#include "model/backend/types.hpp"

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
}

} // namespace backend
