/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/pmp.hpp"

#include "model/mmu/types.hpp"

namespace {
// pmpaddr encodes physical addresses in units of four bytes.
constexpr uint64_t GRAIN_MASK = CONFIG_PMP_GRANULARITY_BYTES / 4 - 1;
} // namespace

PMPConfig::PMPConfig(uint8_t raw) : value(raw & (LOCK | MATCH | R | W | X)) {
  if (!(value & R))
    value &= ~W;
  // When NA4 is unavailable, a write selecting it reads back as NAPOT.
  if (CONFIG_PMP_GRANULARITY_BYTES > 4 && match() == PMPMatch::NA4)
    value |= MATCH;
}

bool PMPConfig::allows(AccessType kind) const {
  switch (kind) {
  case AccessType::FETCH:
    return value & X;
  case AccessType::LOAD:
    return value & R;
  case AccessType::STORE:
    return value & W;
  }
  return false;
}

PMP::PMP(const PMPRegisters &regs) {
  for (unsigned i = 0; i < cfg.size(); ++i) {
    cfg[i] = PMPConfig(regs.cfg[i / 8] >> (8 * (i % 8)));
    addr[i] = regs.addr[i] & ADDR_MASK;
  }
}

PMPRegisters PMP::registers() const {
  PMPRegisters regs;
  for (unsigned i = 0; i < regs.cfg.size(); ++i)
    regs.cfg[i] = read_cfg(i);
  for (unsigned i = 0; i < regs.addr.size(); ++i)
    regs.addr[i] = read_addr(i);
  return regs;
}

uint64_t PMP::read_cfg(unsigned word) const {
  uint64_t value = 0;
  for (unsigned i = 0; i < 8; ++i)
    value |= uint64_t{cfg[8 * word + i].bits()} << (8 * i);
  return value;
}

void PMP::write_cfg(unsigned word, uint64_t value) {
  for (unsigned i = 0; i < 8; ++i) {
    auto &entry = cfg[8 * word + i];
    if (!entry.locked())
      entry = PMPConfig(value >> (8 * i));
  }
}

uint64_t PMP::read_addr(unsigned index) const {
  if (cfg[index].match() == PMPMatch::NAPOT)
    return addr[index] | (GRAIN_MASK >> 1);
  return addr[index] & ~GRAIN_MASK;
}

void PMP::write_addr(unsigned index, uint64_t value, uint64_t mask) {
  if (cfg[index].locked())
    return;
  // A locked TOR entry also locks the address supplying its lower bound.
  if (index + 1 < cfg.size() && cfg[index + 1].locked() &&
      cfg[index + 1].match() == PMPMatch::TOR)
    return;

  mask &= ADDR_MASK;
  addr[index] = (addr[index] & ~mask) | (value & mask);
}

bool PMP::check(uint64_t start, unsigned length, AccessType access_kind,
                PrivilegeMode privilege) const {
  if (length == 0 || start > ~uint64_t{0} - length) {
    return false;
  }
  if (cfg.empty()) {
    return true;
  }

  uint64_t end = start + length;
  for (unsigned i = 0; i < cfg.size(); ++i) {
    PMPMatch match = cfg[i].match();
    uint64_t low = 0;
    uint64_t high = 0;

    switch (match) {
    case PMPMatch::OFF:
      continue;
    case PMPMatch::TOR:
      low = i ? (addr[i - 1] & ~GRAIN_MASK) << 2 : 0;
      high = read_addr(i) << 2;
      if (low >= high)
        continue;
      break;
    case PMPMatch::NA4:
    case PMPMatch::NAPOT: {
      constexpr unsigned ENCODED_BITS = ADDR_BITS + 1;
      uint64_t encoded = read_addr(i) << 1;
      if (match == PMPMatch::NAPOT) {
        encoded |= 1u;
      }
      unsigned ones = static_cast<unsigned>(
          __builtin_ctzll(~encoded | (uint64_t{1} << ENCODED_BITS)));
      uint64_t aligned = encoded & ~((uint64_t{1} << ones) - 1);
      low = (aligned >> 1) << 2;
      high = low + (uint64_t{1} << (ones + 2));
      break;
    }
    }

    if (end <= low || start >= high) {
      continue;
    }
    if (start < low || end > high) {
      return false;
    }
    if (privilege == PrivilegeMode::MACHINE && !cfg[i].locked()) {
      return true;
    }
    return cfg[i].allows(access_kind);
  }

  return privilege == PrivilegeMode::MACHINE;
}
