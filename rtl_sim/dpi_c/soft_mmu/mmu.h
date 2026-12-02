/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_DPI_MMU_H
#define SIM_DPI_MMU_H

#include <array>
#include <cstdint>
#include <memory>

#include "dpi_c/dpi.h"

class OptionSet;

// One soft MMU for the process. Privilege, satp, and PMP change on each
// translation, so they are arguments of translate(), not constructor state.
// A reserved satp MODE stops. It is not a page fault.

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

// Built from one satp CSR. MODE must be Bare, Sv39, Sv48, or Sv57.
// Anything else stops. This class does not report a page fault.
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
  static constexpr unsigned MAX_ENTRIES = 16;
  static constexpr unsigned DEFAULT_GRANULE = 0;
  static_assert(MAX_ENTRIES == 0 || MAX_ENTRIES == 16 || MAX_ENTRIES == 64,
                "RISC-V PMP supports only 0, 16, or 64 entries.");

  PMP() = default;
  // Each RV64 pmpcfg word packs eight entries. The addr array holds the pmpaddr
  // CSRs.
  explicit PMP(const uint64_t *configuration, const uint64_t *addr);
  // True when [addr, addr + length) may do this access.
  bool check(uint64_t addr, unsigned length, AccessType access_kind,
             PrivilegeMode privilege) const;

private:
  std::array<PMPEntry, MAX_ENTRIES> entries{};
  unsigned granule = DEFAULT_GRANULE;
  unsigned num_entries = MAX_ENTRIES;
};

struct MMURequest {
  unsigned char privilege;
  unsigned char mpp;
  unsigned char mprv;
  unsigned char sum;
  unsigned char mxr;
  unsigned char kind;
  uint64_t translation_control;
  uint64_t pmp_config0;
  uint64_t pmp_config2;
  uint64_t pmp_address[16];
  uint64_t virtual_address;
};

struct MMUResponse {
  uint64_t physical_address;
  unsigned char page_fault;
  unsigned char access_fault;
};

struct MMUConfig {
  bool enabled = false;
};

// Created once with the DPI module. CSRs stay on the call that supplied them.
class MMU {
public:
  MMUResponse translate(const MMURequest &request) const;
  bool check_pmp(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t kind,
                 uint64_t addr, unsigned length,
                 const uint64_t configuration[2],
                 const uint64_t pmp_address[16]) const;

private:
  struct AccessContext {
    PrivilegeMode privilege;
    PrivilegeMode mpp;
    bool mprv;
    bool sum;
    bool mxr;
    AccessType kind;
    SATP translation_control;
    PMP protection;
  };

  MMUResponse translate(const AccessContext &access,
                        uint64_t virtual_address) const;
  bool pmp_allows_access(const PMP &protection, uint64_t addr, unsigned length,
                         AccessType access_kind, PrivilegeMode privilege) const;
  PrivilegeMode get_effective_privilege(PrivilegeMode privilege,
                                        PrivilegeMode mpp, bool mprv,
                                        AccessType access_kind) const;
  MMUResponse physical(uint64_t addr) const;
  MMUResponse fault(unsigned char page_fault, unsigned char access_fault) const;
  MMUResponse walk(const AccessContext &access, uint64_t virtual_address) const;
  bool read_pte(const PMP &protection, uint64_t addr, uint64_t *pte) const;
};

class SoftMMU final : public DPIModule {
public:
  SoftMMU();
  ~SoftMMU() override;

  MMUResponse translate(const MMURequest &request);
  bool check_pmp(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t kind,
                 uint64_t addr, unsigned length,
                 const uint64_t configuration[2],
                 const uint64_t pmp_address[16]);

private:
  MMU translator;
};

void register_mmu_options(OptionSet &options);
std::unique_ptr<DPIModule> create_mmu();

#endif
