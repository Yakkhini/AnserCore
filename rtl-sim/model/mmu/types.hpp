/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>
#include <array>
#include <cstdint>

enum class SATPMode : unsigned char {
  BARE = 0,
  SV39 = 8,
  SV48 = 9,
  SV57 = 10,
};

enum class AccessType : unsigned char {
  FETCH = 0,
  LOAD = 1,
  STORE = 2,
};

enum class PrivilegeMode : unsigned char {
  USER = 0,
  SUPERVISOR = 1,
  MACHINE = 3,
};

enum class PMPMatch : unsigned char {
  OFF = 0,
  TOR = 1,
  NA4 = 2,
  NAPOT = 3,
};

// One architectural pmpcfg byte, shared by CSR writes and packed DPI inputs.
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

// Decode an RV64 satp value in Bare, Sv39, Sv48, or Sv57 mode.
// Unsupported satp.MODE encodings throw std::invalid_argument.
class SATP {
public:
  SATP();
  explicit SATP(uint64_t raw);

  // Extract the encoding before applying the hart's satp write rules.
  static constexpr SATPMode decode_mode(uint64_t raw) {
    return static_cast<SATPMode>(raw >> 60);
  }

  SATPMode get_mode() const { return mode; }
  uint64_t get_ppn() const { return ppn; }
  uint16_t get_asid() const { return asid; }
  int get_levels() const;

private:
  SATPMode mode;
  uint64_t ppn;
  uint16_t asid;
};

struct PMP {
  // RV64 packs one configuration byte per PMP entry.
  static constexpr unsigned CFG_WORDS = CONFIG_PMP_ENTRIES / sizeof(uint64_t);
  static constexpr unsigned ADDR_BITS = CONFIG_PA_BITS - 2;
  static constexpr uint64_t ADDR_MASK = (1ull << ADDR_BITS) - 1;

  PMP() = default;
  // One packed RV64 configuration word per eight entries, one address per
  // entry.
  explicit PMP(const uint64_t *pmp_cfg_regs, const uint64_t *pmp_addr_regs);
  // Changing the match mode changes address readback, not the stored bits.
  uint64_t read_addr(unsigned index) const;
  // True when [start, start + length) may do this access.
  bool check(uint64_t start, unsigned length, AccessType access_kind,
             PrivilegeMode privilege) const;

  std::array<PMPConfig, CONFIG_PMP_ENTRIES> cfg{};
  std::array<uint64_t, CONFIG_PMP_ENTRIES> addr{};
};

struct MMUContext {
  PrivilegeMode privilege;
  PrivilegeMode mpp;
  bool mprv;
  bool sum;
  bool mxr;
  SATP satp;
  PMP protection;

  PrivilegeMode effective(AccessType kind) const;
};

struct TranslationRequest {
  uint64_t virtual_address;
  AccessType kind;
};

enum class MMUFault { NONE, PAGE, ACCESS };
struct TranslationResponse {
  uint64_t physical_address;
  MMUFault fault = MMUFault::NONE;
};

struct PhysicalRequest {
  uint64_t address;
  unsigned bytes;

  bool within(uint64_t base, uint64_t size) const {
    return bytes && bytes <= size && address >= base &&
           address - base <= size - bytes;
  }
};

struct PMAResponse {
  bool fetch;
  bool load;
  bool store;
  bool cacheable;
  bool memory;
};
