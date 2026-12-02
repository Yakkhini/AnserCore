/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "dpi_c/soft_mmu/mmu.h"

#include <cstdint>
#include <cstdio>
#include <cstdlib>

#include "session/options.h"

extern "C" uint64_t memory_read(uint64_t offset);

namespace {

constexpr uint64_t RAM_BASE = 0x80000000ull;

template <int LO, int HI> uint64_t extract_bits(uint64_t value) {
  static_assert(LO >= 0 && HI >= LO && HI < 64, "bit range");
  if (HI == 63 && LO == 0) {
    return value;
  }
  uint64_t width = static_cast<uint64_t>(HI - LO + 1);
  uint64_t mask = width == 64 ? ~uint64_t{0} : (uint64_t{1} << width) - 1;
  return (value >> LO) & mask;
}

MMUConfig settings;
SoftMMU *active_instance = nullptr;

constexpr uint64_t PTE_VALID = 1ull << 0;
constexpr uint64_t PTE_READ = 1ull << 1;
constexpr uint64_t PTE_WRITE = 1ull << 2;
constexpr uint64_t PTE_EXECUTE = 1ull << 3;
constexpr uint64_t PTE_USER = 1ull << 4;
constexpr uint64_t PTE_ACCESSED = 1ull << 6;
constexpr uint64_t PTE_DIRTY = 1ull << 7;
constexpr uint64_t PTE_RESERVED = ((1ull << 7) - 1) << 54;
constexpr uint64_t PTE_PBMT = 3ull << 61;
constexpr uint64_t PTE_N = 1ull << 63;
constexpr uint64_t PPN_MASK = (1ull << 44) - 1;

constexpr unsigned VPN_BITS = 9;

void require_privilege(uint8_t raw, PrivilegeMode *privilege) {
  switch (raw) {
  case static_cast<uint8_t>(PrivilegeMode::USER):
  case static_cast<uint8_t>(PrivilegeMode::SUPERVISOR):
  case static_cast<uint8_t>(PrivilegeMode::MACHINE):
    *privilege = static_cast<PrivilegeMode>(raw);
    return;
  default:
    std::fprintf(stderr, "mmu priv %u is not 0, 1, or 3\n", raw);
    std::abort();
  }
}

void require_access(uint8_t raw, AccessType *access_kind) {
  switch (raw) {
  case static_cast<uint8_t>(AccessType::FETCH):
  case static_cast<uint8_t>(AccessType::LOAD):
  case static_cast<uint8_t>(AccessType::STORE):
    *access_kind = static_cast<AccessType>(raw);
    return;
  default:
    std::fprintf(stderr, "mmu access %u is not fetch, load, or store\n", raw);
    std::abort();
  }
}

bool require_bit(uint8_t raw, const char *name) {
  if (raw > 1) {
    std::fprintf(stderr, "mmu %s %u is not 0 or 1\n", name, raw);
    std::abort();
  }
  return raw != 0;
}

bool is_canonical(uint64_t virtual_address, int address_bits) {
  uint64_t sign = (virtual_address >> (address_bits - 1)) & 1ull;
  uint64_t ones = (1ull << (64 - address_bits)) - 1;
  return (virtual_address >> address_bits) == (sign != 0 ? ones : 0);
}

} // namespace

SATP::SATP() : mode(SATPMode::BARE), ppn(0), asid(0) {}

SATP::SATP(uint64_t raw) {
  switch (extract_bits<60, 63>(raw)) {
  case static_cast<unsigned>(SATPMode::BARE):
    mode = SATPMode::BARE;
    break;
  case static_cast<unsigned>(SATPMode::SV39):
    mode = SATPMode::SV39;
    break;
  case static_cast<unsigned>(SATPMode::SV48):
    mode = SATPMode::SV48;
    break;
  case static_cast<unsigned>(SATPMode::SV57):
    mode = SATPMode::SV57;
    break;
  default:
    std::fprintf(stderr, "satp mode %u is not bare, sv39, sv48, or sv57\n",
                 static_cast<unsigned>(extract_bits<60, 63>(raw)));
    std::abort();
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

PMP::PMP(const uint64_t *configuration, const uint64_t *addr) {
  constexpr uint64_t ADDRESS_MASK = (1ull << 54) - 1;
  for (unsigned i = 0; i < MAX_ENTRIES; i++) {
    uint64_t word = configuration[i / 8];
    unsigned shift = (i % 8) * 8u;
    uint8_t raw = static_cast<uint8_t>((word >> shift) & 0xffu);
    raw = static_cast<uint8_t>(raw & 0x9fu);
    if ((raw & 1u) == 0) {
      raw = static_cast<uint8_t>(raw & ~2u);
    }
    PMPMatch match = static_cast<PMPMatch>((raw >> 3) & 0x03u);
    // G == 0 is 4-byte grain and may be NA4. A coarser grain cannot.
    if (granule != 0 && match == PMPMatch::NA4) {
      match = PMPMatch::OFF;
    }
    uint64_t pmp_address = (addr[i] & ADDRESS_MASK);
    if (granule != 0 && (match == PMPMatch::OFF || match == PMPMatch::TOR)) {
      pmp_address &= ~((uint64_t{1} << granule) - 1);
    }
    if (granule >= 2 && match == PMPMatch::NAPOT) {
      pmp_address |= (uint64_t{1} << (granule - 1)) - 1;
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
  if (length == 0 || addr > ~uint64_t{0} - (length - 1u)) {
    return false;
  }
  if (num_entries == 0) {
    return true;
  }

  uint64_t start = addr;
  uint64_t end = addr + length;
  uint64_t previous_pmp_address = 0;
  uint64_t tor_mask =
      granule == 0 ? ~uint64_t{0} : ~((uint64_t{1} << granule) - 1);
  uint64_t napot_fill = granule == 0 ? 0 : (uint64_t{1} << granule) - 1;

  for (unsigned i = 0; i < num_entries; i++) {
    const PMPEntry &item = entries[i];
    PMPMatch match = item.configuration.match;
    uint64_t low = 0;
    uint64_t high = 0;
    bool covered = false;

    switch (match) {
    case PMPMatch::OFF:
      break;
    case PMPMatch::TOR:
      low = (previous_pmp_address & tor_mask) << 2;
      high = (item.addr & tor_mask) << 2;
      covered = low < high;
      break;
    case PMPMatch::NA4:
    case PMPMatch::NAPOT: {
      constexpr unsigned ENCODED_BITS = 55;
      uint64_t encoded = (item.addr << 1) | napot_fill;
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

MMUResponse MMU::translate(const MMURequest &request) const {
  PrivilegeMode privilege;
  PrivilegeMode mpp;
  require_privilege(request.privilege, &privilege);
  require_privilege(request.mpp, &mpp);
  AccessType kind;
  require_access(request.kind, &kind);
  uint64_t configuration[2] = {request.pmp_config0, request.pmp_config2};
  AccessContext access{privilege,
                       mpp,
                       require_bit(request.mprv, "mprv"),
                       require_bit(request.sum, "sum"),
                       require_bit(request.mxr, "mxr"),
                       kind,
                       SATP(request.translation_control),
                       PMP(configuration, request.pmp_address)};
  return translate(access, request.virtual_address);
}

bool MMU::check_pmp(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t kind,
                    uint64_t addr, unsigned length,
                    const uint64_t configuration[2],
                    const uint64_t pmp_address[16]) const {
  PrivilegeMode current_privilege;
  PrivilegeMode effective_mpp;
  require_privilege(privilege, &current_privilege);
  require_privilege(mpp, &effective_mpp);
  AccessType access_kind;
  require_access(kind, &access_kind);
  PMP protection(configuration, pmp_address);
  PrivilegeMode effective_privilege = get_effective_privilege(
      current_privilege, effective_mpp, require_bit(mprv, "mprv"), access_kind);
  return pmp_allows_access(protection, addr, length, access_kind,
                           effective_privilege);
}

PrivilegeMode MMU::get_effective_privilege(PrivilegeMode privilege,
                                           PrivilegeMode mpp, bool mprv,
                                           AccessType access_kind) const {
  if (access_kind != AccessType::FETCH && mprv &&
      privilege == PrivilegeMode::MACHINE) {
    return mpp;
  }
  return privilege;
}

bool MMU::pmp_allows_access(const PMP &protection, uint64_t addr,
                            unsigned length, AccessType access_kind,
                            PrivilegeMode privilege) const {
  return protection.check(addr, length, access_kind, privilege);
}

bool MMU::read_pte(const PMP &protection, uint64_t addr, uint64_t *pte) const {
  if (!pmp_allows_access(protection, addr, 8, AccessType::LOAD,
                         PrivilegeMode::SUPERVISOR)) {
    return false;
  }
  *pte = memory_read(addr - RAM_BASE);
  return true;
}

MMUResponse MMU::physical(uint64_t addr) const {
  MMUResponse result;
  result.physical_address = addr;
  result.page_fault = 0;
  result.access_fault = 0;
  return result;
}

MMUResponse MMU::fault(uint8_t page_fault, uint8_t access_fault) const {
  MMUResponse result;
  result.physical_address = 0;
  result.page_fault = page_fault;
  result.access_fault = access_fault;
  return result;
}

MMUResponse MMU::walk(const AccessContext &access,
                      uint64_t virtual_address) const {
  PrivilegeMode privilege = get_effective_privilege(
      access.privilege, access.mpp, access.mprv, access.kind);
  uint64_t table = access.translation_control.get_ppn() << 12;
  int levels = access.translation_control.get_levels();

  for (int level = levels - 1; level >= 0; level--) {
    unsigned shift = 12u + static_cast<unsigned>(level) * VPN_BITS;
    uint64_t vpn = (virtual_address >> shift) & 0x1ffu;
    uint64_t pte_address = table + vpn * 8;
    uint64_t pte = 0;
    if (!read_pte(access.protection, pte_address, &pte)) {
      return fault(0, 1);
    }
    bool reserved = (pte & PTE_VALID) == 0 ||
                    ((pte & PTE_READ) == 0 && (pte & PTE_WRITE) != 0) ||
                    (pte & (PTE_RESERVED | PTE_PBMT | PTE_N)) != 0;
    if (reserved) {
      return fault(1, 0);
    }
    uint64_t ppn = (pte >> 10) & PPN_MASK;

    // Follow a valid non-leaf PTE to the next page table.
    if ((pte & (PTE_READ | PTE_EXECUTE)) == 0) {
      if (level == 0 || (pte & (PTE_USER | PTE_ACCESSED | PTE_DIRTY)) != 0) {
        return fault(1, 0);
      }
      table = ppn << 12;
      continue;
    }
    // Check whether the effective privilege mode can access this leaf page.
    bool user_page = (pte & PTE_USER) != 0;

    if (privilege == PrivilegeMode::USER) {
      if (!user_page) {
        return fault(1, 0);
      }
    } else if (user_page && (access.kind == AccessType::FETCH || !access.sum)) {
      return fault(1, 0);
    }
    // Check the leaf PTE permissions for the requested access type.
    bool permitted = false;
    if (access.kind == AccessType::FETCH) {
      permitted = (pte & PTE_EXECUTE) != 0;
    } else if (access.kind == AccessType::LOAD) {
      permitted =
          (pte & PTE_READ) != 0 || (access.mxr && (pte & PTE_EXECUTE) != 0);
    } else {
      permitted = (pte & PTE_WRITE) != 0;
    }
    if (!permitted) {
      return fault(1, 0);
    }
    // For a superpage, the low PPN fields must be zero.
    unsigned dropped = static_cast<unsigned>(level) * VPN_BITS;
    uint64_t low_mask = dropped == 0 ? 0 : (1ull << dropped) - 1;
    if ((ppn & low_mask) != 0) {
      return fault(1, 0);
    }
    uint64_t needed =
        PTE_ACCESSED | (access.kind == AccessType::STORE ? PTE_DIRTY : 0);
    if ((pte & needed) != needed) {
      return fault(1, 0);
    }

    uint64_t full = (ppn | ((virtual_address >> 12) & low_mask)) << 12;
    return physical(full | (virtual_address & 0xfffu));
  }

  return fault(1, 0);
}

MMUResponse MMU::translate(const AccessContext &access,
                           uint64_t virtual_address) const {
  PrivilegeMode privilege = get_effective_privilege(
      access.privilege, access.mpp, access.mprv, access.kind);
  if (privilege == PrivilegeMode::MACHINE ||
      access.translation_control.get_mode() == SATPMode::BARE) {
    return physical(virtual_address);
  }

  int width = 12 + access.translation_control.get_levels() * 9;
  if (!is_canonical(virtual_address, width)) {
    return fault(1, 0);
  }
  return walk(access, virtual_address);
}

SoftMMU::SoftMMU() { active_instance = this; }

SoftMMU::~SoftMMU() {
  if (active_instance == this) {
    active_instance = nullptr;
  }
}

MMUResponse SoftMMU::translate(const MMURequest &request) {
  return translator.translate(request);
}

bool SoftMMU::check_pmp(uint8_t privilege, uint8_t mpp, uint8_t mprv,
                        uint8_t kind, uint64_t addr, unsigned length,
                        const uint64_t configuration[2],
                        const uint64_t pmp_address[16]) {
  return translator.check_pmp(privilege, mpp, mprv, kind, addr, length,
                              configuration, pmp_address);
}

void register_mmu_options(OptionSet &options) {
  options.add("mmu", &settings.enabled, "enable the soft MMU");
}

std::unique_ptr<DPIModule> create_mmu() {
  if (!settings.enabled) {
    return nullptr;
  }
  return std::make_unique<SoftMMU>();
}

extern "C" void
mmu_req(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t sum, uint8_t mxr,
        uint8_t kind, uint64_t translation_control, uint64_t virtual_address,
        uint64_t pmp_config0, uint64_t pmp_config2, uint64_t pmp_address0,
        uint64_t pmp_address1, uint64_t pmp_address2, uint64_t pmp_address3,
        uint64_t pmp_address4, uint64_t pmp_address5, uint64_t pmp_address6,
        uint64_t pmp_address7, uint64_t pmp_address8, uint64_t pmp_address9,
        uint64_t pmp_address10, uint64_t pmp_address11, uint64_t pmp_address12,
        uint64_t pmp_address13, uint64_t pmp_address14, uint64_t pmp_address15,
        uint8_t *page_fault, uint8_t *access_fault,
        uint64_t *physical_address) {
  if (active_instance == nullptr) {
    std::fprintf(stderr, "mmu_req called without --mmu\n");
    std::abort();
  }
  MMURequest request{};
  request.privilege = privilege;
  request.mpp = mpp;
  request.mprv = mprv;
  request.sum = sum;
  request.mxr = mxr;
  request.kind = kind;
  request.virtual_address = virtual_address;
  request.translation_control = translation_control;
  request.pmp_config0 = pmp_config0;
  request.pmp_config2 = pmp_config2;
  request.pmp_address[0] = pmp_address0;
  request.pmp_address[1] = pmp_address1;
  request.pmp_address[2] = pmp_address2;
  request.pmp_address[3] = pmp_address3;
  request.pmp_address[4] = pmp_address4;
  request.pmp_address[5] = pmp_address5;
  request.pmp_address[6] = pmp_address6;
  request.pmp_address[7] = pmp_address7;
  request.pmp_address[8] = pmp_address8;
  request.pmp_address[9] = pmp_address9;
  request.pmp_address[10] = pmp_address10;
  request.pmp_address[11] = pmp_address11;
  request.pmp_address[12] = pmp_address12;
  request.pmp_address[13] = pmp_address13;
  request.pmp_address[14] = pmp_address14;
  request.pmp_address[15] = pmp_address15;
  MMUResponse result = active_instance->translate(request);
  *page_fault = result.page_fault;
  *access_fault = result.access_fault;
  *physical_address = result.physical_address;
}

extern "C" unsigned char
pmp_req(uint8_t privilege, uint8_t mpp, uint8_t mprv, uint8_t length,
        uint8_t kind, uint64_t addr, uint64_t pmp_config0, uint64_t pmp_config2,
        uint64_t pmp_address0, uint64_t pmp_address1, uint64_t pmp_address2,
        uint64_t pmp_address3, uint64_t pmp_address4, uint64_t pmp_address5,
        uint64_t pmp_address6, uint64_t pmp_address7, uint64_t pmp_address8,
        uint64_t pmp_address9, uint64_t pmp_address10, uint64_t pmp_address11,
        uint64_t pmp_address12, uint64_t pmp_address13, uint64_t pmp_address14,
        uint64_t pmp_address15) {
  if (active_instance == nullptr) {
    std::fprintf(stderr, "pmp_req called without --mmu\n");
    std::abort();
  }
  uint64_t configuration[2] = {pmp_config0, pmp_config2};
  uint64_t pmp_address[16] = {
      pmp_address0,  pmp_address1,  pmp_address2,  pmp_address3,
      pmp_address4,  pmp_address5,  pmp_address6,  pmp_address7,
      pmp_address8,  pmp_address9,  pmp_address10, pmp_address11,
      pmp_address12, pmp_address13, pmp_address14, pmp_address15,
  };
  return active_instance->check_pmp(privilege, mpp, mprv, kind, addr, length,
                                    configuration, pmp_address)
             ? 1
             : 0;
}
