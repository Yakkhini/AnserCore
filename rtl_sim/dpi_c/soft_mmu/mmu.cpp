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

constexpr uint64_t kRAMBase = 0x80000000ull;

template <int Lo, int Hi> uint64_t bits(uint64_t value) {
  static_assert(Lo >= 0 && Hi >= Lo && Hi < 64, "bit range");
  if (Hi == 63 && Lo == 0) {
    return value;
  }
  uint64_t width = static_cast<uint64_t>(Hi - Lo + 1);
  uint64_t mask = width == 64 ? ~uint64_t{0} : (uint64_t{1} << width) - 1;
  return (value >> Lo) & mask;
}

MMUConfig config;
SoftMMU *current = nullptr;

constexpr uint64_t kPTEV = 1ull << 0;
constexpr uint64_t kPTER = 1ull << 1;
constexpr uint64_t kPTEW = 1ull << 2;
constexpr uint64_t kPTEX = 1ull << 3;
constexpr uint64_t kPTEU = 1ull << 4;
constexpr uint64_t kPTEA = 1ull << 6;
constexpr uint64_t kPTED = 1ull << 7;
constexpr uint64_t kPTEReserved = ((1ull << 7) - 1) << 54;
constexpr uint64_t kPTEPBMT = 3ull << 61;
constexpr uint64_t kPTEN = 1ull << 63;
constexpr uint64_t kPPNMask = (1ull << 44) - 1;

constexpr unsigned kVPNBits = 9;

void require_priv(uint8_t raw, Priv *priv) {
  switch (raw) {
  case static_cast<uint8_t>(Priv::kUser):
  case static_cast<uint8_t>(Priv::kSuper):
  case static_cast<uint8_t>(Priv::kMachine):
    *priv = static_cast<Priv>(raw);
    return;
  default:
    std::fprintf(stderr, "mmu priv %u is not 0, 1, or 3\n", raw);
    std::abort();
  }
}

void require_access(uint8_t raw, AccessType *access) {
  switch (raw) {
  case static_cast<uint8_t>(AccessType::kFetch):
  case static_cast<uint8_t>(AccessType::kLoad):
  case static_cast<uint8_t>(AccessType::kStore):
    *access = static_cast<AccessType>(raw);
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

bool canonical(uint64_t vaddr, int bits) {
  uint64_t sign = (vaddr >> (bits - 1)) & 1ull;
  uint64_t ones = (1ull << (64 - bits)) - 1;
  return (vaddr >> bits) == (sign != 0 ? ones : 0);
}

} // namespace

SATP::SATP() : mode_(SATPMode::kBare), ppn_(0), asid_(0) {}

SATP::SATP(uint64_t raw) {
  switch (bits<60, 63>(raw)) {
  case static_cast<unsigned>(SATPMode::kBare):
    mode_ = SATPMode::kBare;
    break;
  case static_cast<unsigned>(SATPMode::kSv39):
    mode_ = SATPMode::kSv39;
    break;
  case static_cast<unsigned>(SATPMode::kSv48):
    mode_ = SATPMode::kSv48;
    break;
  case static_cast<unsigned>(SATPMode::kSv57):
    mode_ = SATPMode::kSv57;
    break;
  default:
    std::fprintf(stderr, "satp mode %u is not bare, sv39, sv48, or sv57\n",
                 static_cast<unsigned>(bits<60, 63>(raw)));
    std::abort();
  }
  ppn_ = bits<0, 43>(raw);
  asid_ = static_cast<uint16_t>(bits<44, 59>(raw));
}

int SATP::levels() const {
  switch (mode_) {
  case SATPMode::kSv39:
    return 3;
  case SATPMode::kSv48:
    return 4;
  case SATPMode::kSv57:
    return 5;
  case SATPMode::kBare:
    return 0;
  }
  return 0;
}

PMP::PMP(const uint64_t *cfg, const uint64_t *addr) {
  constexpr uint64_t kAddrMask = (1ull << 54) - 1;
  for (unsigned i = 0; i < kNumEntries; i++) {
    uint64_t word = cfg[i / 8];
    unsigned shift = (i % 8) * 8u;
    uint8_t raw = static_cast<uint8_t>((word >> shift) & 0xffu);
    raw = static_cast<uint8_t>(raw & 0x9fu);
    if ((raw & 1u) == 0) {
      raw = static_cast<uint8_t>(raw & ~2u);
    }
    PMPMatch match = static_cast<PMPMatch>((raw >> 3) & 0x03u);
    // G == 0 is 4-byte grain and may be NA4. A coarser grain cannot.
    if (granule != 0 && match == PMPMatch::kNA4) {
      match = PMPMatch::kOff;
    }
    uint64_t pmpaddr = (addr[i] & kAddrMask);
    if (granule != 0 && (match == PMPMatch::kOff || match == PMPMatch::kTOR)) {
      pmpaddr &= ~((uint64_t{1} << granule) - 1);
    }
    if (granule >= 2 && match == PMPMatch::kNAPOT) {
      pmpaddr |= (uint64_t{1} << (granule - 1)) - 1;
      pmpaddr &= kAddrMask;
    }

    entries_[i].cfg.r = (raw & 0x01u) != 0;
    entries_[i].cfg.w = (raw & 0x02u) != 0;
    entries_[i].cfg.x = (raw & 0x04u) != 0;
    entries_[i].cfg.a = match;
    entries_[i].cfg.l = (raw & 0x80u) != 0;
    entries_[i].addr = pmpaddr;
  }
}

bool PMP::check(uint64_t addr, unsigned len, AccessType access,
                Priv priv) const {
  if (len == 0 || addr > ~uint64_t{0} - (len - 1u)) {
    return false;
  }
  if (numEntries == 0) {
    return true;
  }

  uint64_t start = addr;
  uint64_t end = addr + len;
  uint64_t prev_pmpaddr = 0;
  uint64_t tor_mask =
      granule == 0 ? ~uint64_t{0} : ~((uint64_t{1} << granule) - 1);
  uint64_t napot_fill = granule == 0 ? 0 : (uint64_t{1} << granule) - 1;

  for (unsigned i = 0; i < numEntries; i++) {
    const PMPEntry &item = entries_[i];
    PMPMatch match = item.cfg.a;
    uint64_t low = 0;
    uint64_t high = 0;
    bool covered = false;

    switch (match) {
    case PMPMatch::kOff:
      break;
    case PMPMatch::kTOR:
      low = (prev_pmpaddr & tor_mask) << 2;
      high = (item.addr & tor_mask) << 2;
      covered = low < high;
      break;
    case PMPMatch::kNA4:
    case PMPMatch::kNAPOT: {
      constexpr unsigned kEncodedBits = 55;
      uint64_t encoded = (item.addr << 1) | napot_fill;
      if (match == PMPMatch::kNAPOT) {
        encoded |= 1u;
      }
      unsigned ones = static_cast<unsigned>(
          __builtin_ctzll(~encoded | (uint64_t{1} << kEncodedBits)));
      uint64_t aligned = encoded & ~((uint64_t{1} << ones) - 1);
      low = (aligned >> 1) << 2;
      high = low + (uint64_t{1} << (ones + 2));
      covered = true;
      break;
    }
    }

    prev_pmpaddr = item.addr;
    if (!covered || end <= low || start >= high) {
      continue;
    }
    if (start < low || end > high) {
      return false;
    }
    if (priv == Priv::kMachine && !item.cfg.l) {
      return true;
    }
    switch (access) {
    case AccessType::kFetch:
      return item.cfg.x;
    case AccessType::kLoad:
      return item.cfg.r;
    default:
      return item.cfg.w;
    }
  }

  return priv == Priv::kMachine;
}

MMUResp MMU::translate(const MMUReq &req) const {
  Priv priv;
  Priv mpp;
  require_priv(req.priv, &priv);
  require_priv(req.mpp, &mpp);
  AccessType kind;
  require_access(req.kind, &kind);
  uint64_t cfg[2] = {req.pmpcfg0, req.pmpcfg2};
  Access access{priv,
                mpp,
                require_bit(req.mprv, "mprv"),
                require_bit(req.sum, "sum"),
                require_bit(req.mxr, "mxr"),
                kind,
                SATP(req.satp),
                PMP(cfg, req.pmpaddr)};
  return translate(access, req.vaddr);
}

bool MMU::check_pmp(uint8_t priv, uint8_t mpp, uint8_t mprv, uint8_t kind,
                    uint64_t addr, unsigned len, const uint64_t cfg[2],
                    const uint64_t pmpaddr[16]) const {
  Priv current_priv;
  Priv effective_mpp;
  require_priv(priv, &current_priv);
  require_priv(mpp, &effective_mpp);
  AccessType access;
  require_access(kind, &access);
  PMP pmp(cfg, pmpaddr);
  Priv effective_priv =
      effective(current_priv, effective_mpp, require_bit(mprv, "mprv"), access);
  return pmp_ok(pmp, addr, len, access, effective_priv);
}

Priv MMU::effective(Priv priv, Priv mpp, bool mprv, AccessType access) const {
  if (access != AccessType::kFetch && mprv && priv == Priv::kMachine) {
    return mpp;
  }
  return priv;
}

bool MMU::pmp_ok(const PMP &pmp, uint64_t addr, unsigned len, AccessType access,
                 Priv priv) const {
  return pmp.check(addr, len, access, priv);
}

bool MMU::read_pte(const PMP &pmp, uint64_t addr, uint64_t *pte) const {
  if (!pmp_ok(pmp, addr, 8, AccessType::kLoad, Priv::kSuper)) {
    return false;
  }
  *pte = memory_read(addr - kRAMBase);
  return true;
}

MMUResp MMU::physical(uint64_t addr) const {
  MMUResp resp;
  resp.paddr = addr;
  resp.page_fault = 0;
  resp.access_fault = 0;
  return resp;
}

MMUResp MMU::fault(uint8_t page, uint8_t access) const {
  MMUResp resp;
  resp.paddr = 0;
  resp.page_fault = page;
  resp.access_fault = access;
  return resp;
}

MMUResp MMU::walk(const Access &access, uint64_t vaddr) const {
  Priv priv = effective(access.priv, access.mpp, access.mprv, access.kind);
  uint64_t table = access.satp.ppn() << 12;
  int levels = access.satp.levels();

  for (int level = levels - 1; level >= 0; level--) {
    unsigned shift = 12u + static_cast<unsigned>(level) * kVPNBits;
    uint64_t vpn = (vaddr >> shift) & 0x1ffu;
    uint64_t pte_addr = table + vpn * 8;
    uint64_t pte = 0;
    if (!read_pte(access.pmp, pte_addr, &pte)) {
      return fault(0, 1);
    }
    bool reserved = (pte & kPTEV) == 0 ||
                    ((pte & kPTER) == 0 && (pte & kPTEW) != 0) ||
                    (pte & (kPTEReserved | kPTEPBMT | kPTEN)) != 0;
    if (reserved) {
      return fault(1, 0);
    }
    uint64_t ppn = (pte >> 10) & kPPNMask;

    // Follow a valid non-leaf PTE to the next page table.
    if ((pte & (kPTER | kPTEX)) == 0) {
      if (level == 0 || (pte & (kPTEU | kPTEA | kPTED)) != 0) {
        return fault(1, 0);
      }
      table = ppn << 12;
      continue;
    }
    // Check whether the effective privilege mode can access this leaf page.
    bool user_page = (pte & kPTEU) != 0;

    if (priv == Priv::kUser) {
      if (!user_page) {
        return fault(1, 0);
      }
    } else if (user_page &&
               (access.kind == AccessType::kFetch || !access.sum)) {
      return fault(1, 0);
    }
    // Check the leaf PTE permissions for the requested access type.
    bool permitted = false;
    if (access.kind == AccessType::kFetch) {
      permitted = (pte & kPTEX) != 0;
    } else if (access.kind == AccessType::kLoad) {
      permitted = (pte & kPTER) != 0 || (access.mxr && (pte & kPTEX) != 0);
    } else {
      permitted = (pte & kPTEW) != 0;
    }
    if (!permitted) {
      return fault(1, 0);
    }
    // For a superpage, the low PPN fields must be zero.
    unsigned dropped = static_cast<unsigned>(level) * kVPNBits;
    uint64_t low_mask = dropped == 0 ? 0 : (1ull << dropped) - 1;
    if ((ppn & low_mask) != 0) {
      return fault(1, 0);
    }
    uint64_t needed = kPTEA | (access.kind == AccessType::kStore ? kPTED : 0);
    if ((pte & needed) != needed) {
      return fault(1, 0);
    }

    uint64_t full = (ppn | ((vaddr >> 12) & low_mask)) << 12;
    return physical(full | (vaddr & 0xfffu));
  }

  return fault(1, 0);
}

MMUResp MMU::translate(const Access &access, uint64_t vaddr) const {
  Priv priv = effective(access.priv, access.mpp, access.mprv, access.kind);
  if (priv == Priv::kMachine || access.satp.mode() == SATPMode::kBare) {
    return physical(vaddr);
  }

  int width = 12 + access.satp.levels() * 9;
  if (!canonical(vaddr, width)) {
    return fault(1, 0);
  }
  return walk(access, vaddr);
}

SoftMMU::SoftMMU() { current = this; }

SoftMMU::~SoftMMU() {
  if (current == this) {
    current = nullptr;
  }
}

MMUResp SoftMMU::translate(const MMUReq &req) { return mmu_.translate(req); }

bool SoftMMU::check_pmp(uint8_t priv, uint8_t mpp, uint8_t mprv, uint8_t kind,
                        uint64_t addr, unsigned len, const uint64_t cfg[2],
                        const uint64_t pmpaddr[16]) {
  return mmu_.check_pmp(priv, mpp, mprv, kind, addr, len, cfg, pmpaddr);
}

void register_mmu_options(OptionSet &options) {
  options.add("mmu", &config.enable, "enable the soft MMU");
}

std::unique_ptr<DPIModule> create_mmu() {
  if (!config.enable) {
    return nullptr;
  }
  return std::make_unique<SoftMMU>();
}

extern "C" void mmu_req(uint8_t priv, uint8_t mpp, uint8_t mprv, uint8_t sum,
                        uint8_t mxr, uint8_t kind, uint64_t satp,
                        uint64_t vaddr, uint64_t pmpcfg0, uint64_t pmpcfg2,
                        uint64_t pmpaddr0, uint64_t pmpaddr1, uint64_t pmpaddr2,
                        uint64_t pmpaddr3, uint64_t pmpaddr4, uint64_t pmpaddr5,
                        uint64_t pmpaddr6, uint64_t pmpaddr7, uint64_t pmpaddr8,
                        uint64_t pmpaddr9, uint64_t pmpaddr10,
                        uint64_t pmpaddr11, uint64_t pmpaddr12,
                        uint64_t pmpaddr13, uint64_t pmpaddr14,
                        uint64_t pmpaddr15, uint8_t *page_fault,
                        uint8_t *access_fault, uint64_t *paddr) {
  if (current == nullptr) {
    std::fprintf(stderr, "mmu_req called without --mmu\n");
    std::abort();
  }
  MMUReq req{};
  req.priv = priv;
  req.mpp = mpp;
  req.mprv = mprv;
  req.sum = sum;
  req.mxr = mxr;
  req.kind = kind;
  req.vaddr = vaddr;
  req.satp = satp;
  req.pmpcfg0 = pmpcfg0;
  req.pmpcfg2 = pmpcfg2;
  req.pmpaddr[0] = pmpaddr0;
  req.pmpaddr[1] = pmpaddr1;
  req.pmpaddr[2] = pmpaddr2;
  req.pmpaddr[3] = pmpaddr3;
  req.pmpaddr[4] = pmpaddr4;
  req.pmpaddr[5] = pmpaddr5;
  req.pmpaddr[6] = pmpaddr6;
  req.pmpaddr[7] = pmpaddr7;
  req.pmpaddr[8] = pmpaddr8;
  req.pmpaddr[9] = pmpaddr9;
  req.pmpaddr[10] = pmpaddr10;
  req.pmpaddr[11] = pmpaddr11;
  req.pmpaddr[12] = pmpaddr12;
  req.pmpaddr[13] = pmpaddr13;
  req.pmpaddr[14] = pmpaddr14;
  req.pmpaddr[15] = pmpaddr15;
  MMUResp resp = current->translate(req);
  *page_fault = resp.page_fault;
  *access_fault = resp.access_fault;
  *paddr = resp.paddr;
}

extern "C" unsigned char
pmp_req(uint8_t priv, uint8_t mpp, uint8_t mprv, uint8_t len, uint8_t kind,
        uint64_t addr, uint64_t pmpcfg0, uint64_t pmpcfg2, uint64_t pmpaddr0,
        uint64_t pmpaddr1, uint64_t pmpaddr2, uint64_t pmpaddr3,
        uint64_t pmpaddr4, uint64_t pmpaddr5, uint64_t pmpaddr6,
        uint64_t pmpaddr7, uint64_t pmpaddr8, uint64_t pmpaddr9,
        uint64_t pmpaddr10, uint64_t pmpaddr11, uint64_t pmpaddr12,
        uint64_t pmpaddr13, uint64_t pmpaddr14, uint64_t pmpaddr15) {
  if (current == nullptr) {
    std::fprintf(stderr, "pmp_req called without --mmu\n");
    std::abort();
  }
  uint64_t cfg[2] = {pmpcfg0, pmpcfg2};
  uint64_t pmpaddr[16] = {
      pmpaddr0,  pmpaddr1,  pmpaddr2,  pmpaddr3,  pmpaddr4,  pmpaddr5,
      pmpaddr6,  pmpaddr7,  pmpaddr8,  pmpaddr9,  pmpaddr10, pmpaddr11,
      pmpaddr12, pmpaddr13, pmpaddr14, pmpaddr15,
  };
  return current->check_pmp(priv, mpp, mprv, kind, addr, len, cfg, pmpaddr) ? 1
                                                                            : 0;
}
