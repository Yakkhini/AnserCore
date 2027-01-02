/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "model/memory/memory.hpp"

#include <stdexcept>
#include <string>

namespace {
template <int LO, int HI> uint64_t extract_bits(uint64_t value) {
  static_assert(LO >= 0 && HI >= LO && HI < 64, "bit range");
  if (HI == 63 && LO == 0) {
    return value;
  }
  uint64_t width = static_cast<uint64_t>(HI - LO + 1);
  uint64_t mask = width == 64 ? ~uint64_t{0} : (uint64_t{1} << width) - 1;
  return (value >> LO) & mask;
}

bool is_canonical(uint64_t virtual_address, int address_bits) {
  uint64_t sign = (virtual_address >> (address_bits - 1)) & 1ull;
  uint64_t ones = (1ull << (64 - address_bits)) - 1;
  return (virtual_address >> address_bits) == (sign != 0 ? ones : 0);
}

} // namespace

SATP::SATP() : mode(SATPMode::BARE), ppn(0), asid(0) {}

SATP::SATP(uint64_t raw) : mode(decode_mode(raw)) {
  switch (mode) {
  case SATPMode::BARE:
  case SATPMode::SV39:
  case SATPMode::SV48:
  case SATPMode::SV57:
    break;
  default:
    throw std::invalid_argument("unsupported satp.MODE: " +
                                std::to_string(static_cast<unsigned>(mode)));
  }
  ppn = extract_bits<0, 43>(raw);
  asid = static_cast<uint16_t>(extract_bits<44, 59>(raw));
}

int SATP::get_levels() const {
  switch (mode) {
  case SATPMode::SV39:
    return 3;
  case SATPMode::SV48:
    return 4;
  case SATPMode::SV57:
    return 5;
  case SATPMode::BARE:
    return 0;
  }
  return 0;
}

PrivilegeMode MMUContext::effective(AccessType kind) const {
  if (kind != AccessType::FETCH && mprv && privilege == PrivilegeMode::MACHINE)
    return mpp;
  return privilege;
}

SoftMMU::SoftMMU(const Memory &memory) : ram(memory) {
  constexpr uint64_t PA_LIMIT = 1ull << CONFIG_PA_BITS;
  if (CONFIG_SOC_RAM_BASE >= PA_LIMIT ||
      ram.size() > PA_LIMIT - CONFIG_SOC_RAM_BASE)
    throw std::invalid_argument(
        "RAM window exceeds MMU physical address width");
}

TranslationResponse SoftMMU::translate(TranslationRequest req,
                                       const MMUContext &ctx) const {
  TranslationResponse result{req.virtual_address};
  if (ctx.effective(req.kind) != PrivilegeMode::MACHINE &&
      ctx.satp.get_mode() != SATPMode::BARE) {
    if (!is_canonical(req.virtual_address, 12 + ctx.satp.get_levels() * 9))
      return {0, MMUFault::PAGE};
    result = walk(req, ctx);
  }
  if (result.fault == MMUFault::NONE && !valid_pa(result.physical_address))
    return {0, MMUFault::ACCESS};
  return result;
}

bool SoftMMU::check_pmp(PhysicalRequest req, AccessType kind,
                        const MMUContext &ctx) {
  return ctx.protection.check(req.address, req.bytes, kind,
                              ctx.effective(kind));
}
