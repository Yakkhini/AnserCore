/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"
#include "service/memory/memory.hpp"
#include <cstdio>
#include <cstdlib>

#include <stdexcept>
#include <string>

namespace {
template <typename Callback> auto invoke(const char *name, Callback callback) {
  try {
    return callback();
  } catch (const std::exception &error) {
    std::fprintf(stderr, "%s: %s\n", name, error.what());
    std::abort();
  }
}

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
        uint8_t kind, uint64_t satp, uint64_t virtual_address, uint64_t pmpcfg0,
        uint64_t pmpcfg2, uint64_t pmpaddr0, uint64_t pmpaddr1,
        uint64_t pmpaddr2, uint64_t pmpaddr3, uint64_t pmpaddr4,
        uint64_t pmpaddr5, uint64_t pmpaddr6, uint64_t pmpaddr7,
        uint64_t pmpaddr8, uint64_t pmpaddr9, uint64_t pmpaddr10,
        uint64_t pmpaddr11, uint64_t pmpaddr12, uint64_t pmpaddr13,
        uint64_t pmpaddr14, uint64_t pmpaddr15, uint8_t *page_fault,
        uint8_t *access_fault, uint64_t *physical_address) {
  uint64_t pmp_cfg_regs[2] = {pmpcfg0, pmpcfg2};
  uint64_t pmp_addr_regs[16] = {
      pmpaddr0,  pmpaddr1,  pmpaddr2,  pmpaddr3,  pmpaddr4,  pmpaddr5,
      pmpaddr6,  pmpaddr7,  pmpaddr8,  pmpaddr9,  pmpaddr10, pmpaddr11,
      pmpaddr12, pmpaddr13, pmpaddr14, pmpaddr15,
  };

  auto result = invoke(__func__, [&]() {
    auto ctx = context(privilege, mpp, mprv, pmp_cfg_regs, pmp_addr_regs);
    ctx.sum = decode_bit(sum, "sum");
    ctx.mxr = decode_bit(mxr, "mxr");
    ctx.satp = SATP(satp);
    return SoftMMU(*current_memory())
        .translate({virtual_address, decode_access(kind)}, ctx);
  });
  *page_fault = result.fault == MMUFault::PAGE;
  *access_fault = result.fault == MMUFault::ACCESS;
  *physical_address = result.physical_address;
}

extern "C" unsigned char
pmp_req(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t length,
        uint8_t kind, uint64_t addr, uint64_t pmpcfg0, uint64_t pmpcfg2,
        uint64_t pmpaddr0, uint64_t pmpaddr1, uint64_t pmpaddr2,
        uint64_t pmpaddr3, uint64_t pmpaddr4, uint64_t pmpaddr5,
        uint64_t pmpaddr6, uint64_t pmpaddr7, uint64_t pmpaddr8,
        uint64_t pmpaddr9, uint64_t pmpaddr10, uint64_t pmpaddr11,
        uint64_t pmpaddr12, uint64_t pmpaddr13, uint64_t pmpaddr14,
        uint64_t pmpaddr15) {
  uint64_t pmp_cfg_regs[2] = {pmpcfg0, pmpcfg2};
  uint64_t pmp_addr_regs[16] = {
      pmpaddr0,  pmpaddr1,  pmpaddr2,  pmpaddr3,  pmpaddr4,  pmpaddr5,
      pmpaddr6,  pmpaddr7,  pmpaddr8,  pmpaddr9,  pmpaddr10, pmpaddr11,
      pmpaddr12, pmpaddr13, pmpaddr14, pmpaddr15,
  };

  return invoke(__func__, [&]() {
    if (!length)
      invalid_field("length", length);
    return SoftMMU::check_pmp(
        {addr, length}, decode_access(kind),
        context(privilege, mpp, mprv, pmp_cfg_regs, pmp_addr_regs));
  });
}

extern "C" void pma_req(uint64_t addr, uint8_t length, uint8_t *fetch,
                        uint8_t *load, uint8_t *store, uint8_t *cacheable,
                        uint8_t *memory) {
  const auto PMA = invoke(__func__, [&]() {
    if (!length)
      invalid_field("length", length);
    return SoftMMU(*current_memory()).check_pma({addr, length});
  });
  *fetch = PMA.fetch;
  *load = PMA.load;
  *store = PMA.store;
  *cacheable = PMA.cacheable;
  *memory = PMA.memory;
}
