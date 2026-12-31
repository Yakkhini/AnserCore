/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "dpi_c/context.hpp"
#include "model/models.hpp"

#include <algorithm>
#include <array>
#include <stdexcept>
#include <string>

namespace {
[[noreturn]] void invalid_field(const char *field, uint8_t raw) {
  throw std::invalid_argument(std::string("invalid ") + field + ": " +
                              std::to_string(raw));
}

PrivilegeMode decode_privilege(uint8_t raw, const char *field) {
  switch (static_cast<PrivilegeMode>(raw)) {
  case PrivilegeMode::USER:
  case PrivilegeMode::SUPERVISOR:
  case PrivilegeMode::MACHINE:
    return static_cast<PrivilegeMode>(raw);
  default:
    invalid_field(field, raw);
  }
}

AccessType decode_access(uint8_t raw) {
  switch (static_cast<AccessType>(raw)) {
  case AccessType::FETCH:
  case AccessType::LOAD:
  case AccessType::STORE:
    return static_cast<AccessType>(raw);
  default:
    invalid_field("access kind", raw);
  }
}

bool decode_bit(uint8_t raw, const char *field) {
  if (raw > 1)
    invalid_field(field, raw);
  return raw != 0;
}

// Packed RV64 pmpcfg words followed by one pmpaddr per PMP entry.
static_assert(CONFIG_PMP_ENTRIES == 16,
              "PMP layout must match the RTL DPI ports");
using PMPWords = std::array<uint64_t, PMP::CFG_WORDS + CONFIG_PMP_ENTRIES>;

MMUContext context(uint8_t privilege, uint8_t mpp, uint8_t mprv,
                   const DpiLong *words) {
  PMPWords packed;
  std::copy_n(words, packed.size(), packed.begin());
  return {decode_privilege(privilege, "privilege"),
          decode_privilege(mpp, "mpp"),
          decode_bit(mprv, "mprv"),
          false,
          false,
          {},
          PMP(packed.data(), packed.data() + PMP::CFG_WORDS)};
}
} // namespace

extern "C" void mmu_req(uint8_t privilege, uint8_t mpp, uint8_t mprv,
                        uint8_t sum, uint8_t mxr, uint8_t kind, DpiLong satp,
                        DpiLong virtual_address, const DpiLong *words,
                        uint8_t *page_fault, uint8_t *access_fault,
                        DpiLong *physical_address) {
  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto ctx = context(privilege, mpp, mprv, words);
    ctx.sum = decode_bit(sum, "sum");
    ctx.mxr = decode_bit(mxr, "mxr");
    ctx.satp = SATP(satp);
    return dpi.models.mmu.translate({virtual_address, decode_access(kind)},
                                    ctx);
  });
  *page_fault = result.fault == MMUFault::PAGE;
  *access_fault = result.fault == MMUFault::ACCESS;
  *physical_address = result.physical_address;
}

extern "C" unsigned char pmp_req(uint8_t privilege, uint8_t mpp, uint8_t mprv,
                                 uint8_t length, uint8_t kind, DpiLong addr,
                                 const DpiLong *words) {
  return DPIContext::invoke(__func__, [&](DPIContext &) {
    if (!length)
      invalid_field("length", length);
    return SoftMMU::check_pmp({addr, length}, decode_access(kind),
                              context(privilege, mpp, mprv, words));
  });
}

extern "C" void pma_req(DpiLong addr, uint8_t length, uint8_t *fetch,
                        uint8_t *load, uint8_t *store, uint8_t *cacheable,
                        uint8_t *memory) {
  const auto PMA = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    if (!length)
      invalid_field("length", length);
    return dpi.models.mmu.check_pma({addr, length});
  });
  *fetch = PMA.fetch;
  *load = PMA.load;
  *store = PMA.store;
  *cacheable = PMA.cacheable;
  *memory = PMA.memory;
}
