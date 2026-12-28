/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "dpi_c/context.hpp"
#include "model/models.hpp"

#include <stdexcept>
#include <string>

namespace {
static_assert(MMUParams::PMP_ENTRIES <= 16,
              "MMU DPI supplies only pmpaddr0 through pmpaddr15");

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

MMUContext context(uint8_t privilege, uint8_t mpp, uint8_t mprv,
                   const uint64_t *cfg, const uint64_t *addr) {
  MMUContext ctx{};
  ctx.privilege = decode_privilege(privilege, "privilege");
  ctx.mpp = decode_privilege(mpp, "mpp");
  ctx.mprv = decode_bit(mprv, "mprv");
  ctx.protection = PMP(cfg, addr);
  return ctx;
}
} // namespace

extern "C" void
mmu_req(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t sum, uint8_t mxr,
        uint8_t kind, DpiLong satp, DpiLong virtual_address, DpiLong pmpcfg0,
        DpiLong pmpcfg2, DpiLong pmpaddr0, DpiLong pmpaddr1, DpiLong pmpaddr2,
        DpiLong pmpaddr3, DpiLong pmpaddr4, DpiLong pmpaddr5, DpiLong pmpaddr6,
        DpiLong pmpaddr7, DpiLong pmpaddr8, DpiLong pmpaddr9, DpiLong pmpaddr10,
        DpiLong pmpaddr11, DpiLong pmpaddr12, DpiLong pmpaddr13,
        DpiLong pmpaddr14, DpiLong pmpaddr15, uint8_t *page_fault,
        uint8_t *access_fault, DpiLong *physical_address) {
  uint64_t pmp_cfg_regs[2] = {pmpcfg0, pmpcfg2};
  uint64_t pmp_addr_regs[16] = {
      pmpaddr0,  pmpaddr1,  pmpaddr2,  pmpaddr3,  pmpaddr4,  pmpaddr5,
      pmpaddr6,  pmpaddr7,  pmpaddr8,  pmpaddr9,  pmpaddr10, pmpaddr11,
      pmpaddr12, pmpaddr13, pmpaddr14, pmpaddr15,
  };

  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto ctx = context(privilege, mpp, mprv, pmp_cfg_regs, pmp_addr_regs);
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

extern "C" unsigned char
pmp_req(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t length,
        uint8_t kind, DpiLong addr, DpiLong pmpcfg0, DpiLong pmpcfg2,
        DpiLong pmpaddr0, DpiLong pmpaddr1, DpiLong pmpaddr2, DpiLong pmpaddr3,
        DpiLong pmpaddr4, DpiLong pmpaddr5, DpiLong pmpaddr6, DpiLong pmpaddr7,
        DpiLong pmpaddr8, DpiLong pmpaddr9, DpiLong pmpaddr10,
        DpiLong pmpaddr11, DpiLong pmpaddr12, DpiLong pmpaddr13,
        DpiLong pmpaddr14, DpiLong pmpaddr15) {
  uint64_t pmp_cfg_regs[2] = {pmpcfg0, pmpcfg2};
  uint64_t pmp_addr_regs[16] = {
      pmpaddr0,  pmpaddr1,  pmpaddr2,  pmpaddr3,  pmpaddr4,  pmpaddr5,
      pmpaddr6,  pmpaddr7,  pmpaddr8,  pmpaddr9,  pmpaddr10, pmpaddr11,
      pmpaddr12, pmpaddr13, pmpaddr14, pmpaddr15,
  };

  return DPIContext::invoke(__func__, [&](DPIContext &) {
    if (!length)
      invalid_field("length", length);
    return SoftMMU::check_pmp(
        {addr, length}, decode_access(kind),
        context(privilege, mpp, mprv, pmp_cfg_regs, pmp_addr_regs));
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
