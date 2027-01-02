/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>
#include <array>
#include <cstdint>

enum class AccessType : unsigned char;
enum class PrivilegeMode : unsigned char;
struct PMPRegisters;

enum class PMPMatch : unsigned char {
  OFF = 0,
  TOR = 1,
  NA4 = 2,
  NAPOT = 3,
};

// One architectural pmpcfg byte.
class PMPConfig {
public:
  PMPConfig() = default;
  explicit PMPConfig(uint8_t raw);

  uint8_t bits() const { return value; }
  bool locked() const { return value & LOCK; }
  PMPMatch match() const { return static_cast<PMPMatch>((value & MATCH) >> 3); }
  bool allows(AccessType kind) const;

private:
  static constexpr uint8_t LOCK = 0x80, MATCH = 0x18;
  static constexpr uint8_t R = 1, W = 2, X = 4;
  uint8_t value = 0;
};

class PMP {
public:
  PMP() = default;
  explicit PMP(const PMPRegisters &regs);
  PMPRegisters registers() const;

  // RV64 configuration words each hold eight entries.
  uint64_t read_cfg(unsigned word) const;
  void write_cfg(unsigned word, uint64_t value);
  // Changing the match mode changes address readback, not the stored bits.
  uint64_t read_addr(unsigned index) const;
  void write_addr(unsigned index, uint64_t value, uint64_t mask);

  bool check(uint64_t start, unsigned length, AccessType access_kind,
             PrivilegeMode privilege) const;

private:
  static constexpr unsigned ADDR_BITS = CONFIG_PA_BITS - 2;
  static constexpr uint64_t ADDR_MASK = (1ull << ADDR_BITS) - 1;
  std::array<PMPConfig, CONFIG_PMP_ENTRIES> cfg{};
  std::array<uint64_t, CONFIG_PMP_ENTRIES> addr{};
};
