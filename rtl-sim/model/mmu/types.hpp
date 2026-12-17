/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/params.hpp"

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

struct PMPConfig {
  bool locked;
  PMPMatch match;
  bool execute;
  bool write;
  bool read;
};

struct PMPEntry {
  PMPConfig configuration;
  uint64_t addr = 0;
};

// Decode an RV64 satp value in Bare, Sv39, Sv48, or Sv57 mode.
// Unsupported satp.MODE encodings throw std::invalid_argument.
class SATP {
public:
  SATP();
  explicit SATP(uint64_t raw);

  SATPMode get_mode() const { return mode; }
  uint64_t get_ppn() const { return ppn; }
  uint16_t get_asid() const { return asid; }
  int get_levels() const;

private:
  SATPMode mode;
  uint64_t ppn;
  uint16_t asid;
};

class PMP {
public:
  PMP() = default;
  // One packed RV64 configuration word per eight entries, one address per
  // entry.
  explicit PMP(const uint64_t *pmp_cfg_regs, const uint64_t *pmp_addr_regs);
  // True when [addr, addr + length) may do this access.
  bool check(uint64_t addr, unsigned length, AccessType access_kind,
             PrivilegeMode privilege) const;

private:
  std::array<PMPEntry, MMUParams::PMP_ENTRIES> entries{};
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
};

struct PMAResponse {
  bool fetch;
  bool load;
  bool store;
  bool cacheable;
  bool memory;
};
