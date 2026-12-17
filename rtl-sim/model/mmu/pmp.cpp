/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

namespace {
constexpr uint64_t GRAIN_MASK = (1ull << MMUParams::PMP_GRANULE) - 1;
} // namespace

PMP::PMP(const uint64_t *pmp_cfg_regs, const uint64_t *pmp_addr_regs) {
  constexpr uint64_t ADDRESS_MASK = (1ull << MMUParams::PMP_ADDR_BITS) - 1;
  for (unsigned i = 0; i < entries.size(); i++) {
    uint64_t word = pmp_cfg_regs[i / 8];
    unsigned shift = (i % 8) * 8u;
    uint8_t raw = static_cast<uint8_t>((word >> shift) & 0xffu);
    raw = static_cast<uint8_t>(raw & 0x9fu);
    if ((raw & 1u) == 0) {
      raw = static_cast<uint8_t>(raw & ~2u);
    }
    PMPMatch match = static_cast<PMPMatch>((raw >> 3) & 0x03u);
    // G == 0 is 4-byte grain and may be NA4. A coarser grain cannot.
    if (MMUParams::PMP_GRANULE != 0 && match == PMPMatch::NA4) {
      match = PMPMatch::OFF;
    }
    uint64_t pmp_address = (pmp_addr_regs[i] & ADDRESS_MASK);
    if (MMUParams::PMP_GRANULE != 0 &&
        (match == PMPMatch::OFF || match == PMPMatch::TOR)) {
      pmp_address &= ~GRAIN_MASK;
    }
    if (match == PMPMatch::NAPOT) {
      pmp_address |= GRAIN_MASK >> 1;
      pmp_address &= ADDRESS_MASK;
    }

    entries[i].configuration.read = (raw & 0x01u) != 0;
    entries[i].configuration.write = (raw & 0x02u) != 0;
    entries[i].configuration.execute = (raw & 0x04u) != 0;
    entries[i].configuration.match = match;
    entries[i].configuration.locked = (raw & 0x80u) != 0;
    entries[i].addr = pmp_address;
  }
}

bool PMP::check(uint64_t addr, unsigned length, AccessType access_kind,
                PrivilegeMode privilege) const {
  if (length == 0 || addr > ~uint64_t{0} - length) {
    return false;
  }
  if (entries.empty()) {
    return true;
  }

  uint64_t start = addr;
  uint64_t end = addr + length;
  uint64_t previous_pmp_address = 0;
  for (unsigned i = 0; i < entries.size(); i++) {
    const PMPEntry &item = entries[i];
    PMPMatch match = item.configuration.match;
    uint64_t low = 0;
    uint64_t high = 0;
    bool covered = false;

    switch (match) {
    case PMPMatch::OFF:
      break;
    case PMPMatch::TOR:
      low = (previous_pmp_address & ~GRAIN_MASK) << 2;
      high = (item.addr & ~GRAIN_MASK) << 2;
      covered = low < high;
      break;
    case PMPMatch::NA4:
    case PMPMatch::NAPOT: {
      constexpr unsigned ENCODED_BITS = MMUParams::PMP_ADDR_BITS + 1;
      uint64_t encoded = (item.addr << 1) | GRAIN_MASK;
      if (match == PMPMatch::NAPOT) {
        encoded |= 1u;
      }
      unsigned ones = static_cast<unsigned>(
          __builtin_ctzll(~encoded | (uint64_t{1} << ENCODED_BITS)));
      uint64_t aligned = encoded & ~((uint64_t{1} << ones) - 1);
      low = (aligned >> 1) << 2;
      high = low + (uint64_t{1} << (ones + 2));
      covered = true;
      break;
    }
    }

    previous_pmp_address = item.addr;
    if (!covered || end <= low || start >= high) {
      continue;
    }
    if (start < low || end > high) {
      return false;
    }
    if (privilege == PrivilegeMode::MACHINE && !item.configuration.locked) {
      return true;
    }
    switch (access_kind) {
    case AccessType::FETCH:
      return item.configuration.execute;
    case AccessType::LOAD:
      return item.configuration.read;
    default:
      return item.configuration.write;
    }
  }

  return privilege == PrivilegeMode::MACHINE;
}

bool SoftMMU::check_pmp(PhysicalRequest req, AccessType kind,
                        const MMUContext &ctx) {
  return ctx.protection.check(req.address, req.bytes, kind,
                              ctx.effective(kind));
}
