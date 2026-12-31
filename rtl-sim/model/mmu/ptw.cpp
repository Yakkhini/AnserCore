/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "model/memory/memory.hpp"

namespace {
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

} // namespace

bool SoftMMU::read_pte(const PMP &protection, uint64_t addr,
                       uint64_t *pte) const {
  // Implicit page-table reads use S-mode permissions, not the issuer's.
  if (!valid_pa(addr) ||
      !protection.check(addr, 8, AccessType::LOAD, PrivilegeMode::SUPERVISOR))
    return false;
  const auto PMA = check_pma({addr, 8});
  if (!PMA.memory || !PMA.load)
    return false;
  return ram.read(addr - CONFIG_SOC_RAM_BASE, sizeof(*pte), pte);
}

TranslationResponse SoftMMU::walk(TranslationRequest req,
                                  const MMUContext &ctx) const {
  const auto PRIVILEGE = ctx.effective(req.kind);
  const auto VA = req.virtual_address;
  uint64_t table = ctx.satp.get_ppn() << 12;
  int levels = ctx.satp.get_levels();

  for (int level = levels - 1; level >= 0; level--) {
    unsigned shift = 12u + static_cast<unsigned>(level) * VPN_BITS;
    uint64_t vpn = (VA >> shift) & 0x1ffu;
    uint64_t pte_address = table + vpn * 8;
    uint64_t pte = 0;
    if (!read_pte(ctx.protection, pte_address, &pte)) {
      return {0, MMUFault::ACCESS};
    }
    bool reserved = (pte & PTE_VALID) == 0 ||
                    ((pte & PTE_READ) == 0 && (pte & PTE_WRITE) != 0) ||
                    (pte & (PTE_RESERVED | PTE_PBMT | PTE_N)) != 0;
    if (reserved) {
      return {0, MMUFault::PAGE};
    }
    uint64_t ppn = (pte >> 10) & PPN_MASK;

    // Follow a valid non-leaf PTE to the next page table.
    if ((pte & (PTE_READ | PTE_EXECUTE)) == 0) {
      if (level == 0 || (pte & (PTE_USER | PTE_ACCESSED | PTE_DIRTY)) != 0) {
        return {0, MMUFault::PAGE};
      }
      table = ppn << 12;
      continue;
    }
    // Check whether the effective privilege mode can access this leaf page.
    bool user_page = (pte & PTE_USER) != 0;

    if (PRIVILEGE == PrivilegeMode::USER) {
      if (!user_page) {
        return {0, MMUFault::PAGE};
      }
    } else if (user_page && (req.kind == AccessType::FETCH || !ctx.sum)) {
      return {0, MMUFault::PAGE};
    }
    // Check the leaf PTE permissions for the requested access type.
    bool permitted = false;
    if (req.kind == AccessType::FETCH) {
      permitted = (pte & PTE_EXECUTE) != 0;
    } else if (req.kind == AccessType::LOAD) {
      permitted =
          (pte & PTE_READ) != 0 || (ctx.mxr && (pte & PTE_EXECUTE) != 0);
    } else {
      permitted = (pte & PTE_WRITE) != 0;
    }
    if (!permitted) {
      return {0, MMUFault::PAGE};
    }
    // For a superpage, the low PPN fields must be zero.
    unsigned dropped = static_cast<unsigned>(level) * VPN_BITS;
    uint64_t low_mask = dropped == 0 ? 0 : (1ull << dropped) - 1;
    if ((ppn & low_mask) != 0) {
      return {0, MMUFault::PAGE};
    }
    uint64_t needed =
        PTE_ACCESSED | (req.kind == AccessType::STORE ? PTE_DIRTY : 0);
    if ((pte & needed) != needed) {
      return {0, MMUFault::PAGE};
    }

    uint64_t full = (ppn | ((VA >> 12) & low_mask)) << 12;
    return {full | (VA & 0xfffu)};
  }

  return {0, MMUFault::PAGE};
}
