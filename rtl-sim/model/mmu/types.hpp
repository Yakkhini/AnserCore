/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/pmp.hpp"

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

// Architectural CSR values, with eight configuration bytes per RV64 word.
struct PMPRegisters {
  static constexpr unsigned CFG_WORDS = CONFIG_PMP_ENTRIES / sizeof(uint64_t);
  std::array<uint64_t, CFG_WORDS> cfg{};
  std::array<uint64_t, CONFIG_PMP_ENTRIES> addr{};
};

struct MMUContext {
  PrivilegeMode privilege;
  PrivilegeMode mpp;
  bool mprv;
  bool sum;
  bool mxr;
  SATP satp;
  // Borrow the decoded protection state for the duration of this request.
  const PMP &protection;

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

enum class Device { NONE, CLINT, PLIC, UART };

struct DeviceAddress {
  Device target;
  uint64_t offset;
};

struct PMAResponse {
  bool fetch;
  bool load;
  bool store;
  bool cacheable;
  bool memory;
  DeviceAddress device{};
};
