/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include <stdexcept>
#include <string>

namespace {
bool is_canonical(uint64_t virtual_address, int address_bits) {
  uint64_t sign = (virtual_address >> (address_bits - 1)) & 1ull;
  uint64_t ones = (1ull << (64 - address_bits)) - 1;
  return (virtual_address >> address_bits) == (sign != 0 ? ones : 0);
}

} // namespace

SATP::SATP(uint64_t raw)
    : mode(decode_mode(raw)), ppn(raw & ((1ull << 44) - 1)) {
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

bool SoftMMU::check_pmp(uint64_t pa, AccessType kind, const MMUContext &ctx) {
  return ctx.protection.check(pa, kind, ctx.effective(kind));
}
