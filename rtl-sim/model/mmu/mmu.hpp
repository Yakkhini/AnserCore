/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/types.hpp"

class MemoryService;

class SoftMMU {
public:
  explicit SoftMMU(MemoryService &ram);

  // Translation checks the PA width. Final PMP and PMA use the caller's
  // actual byte range, even for Bare and M-mode accesses.
  TranslationResponse translate(TranslationRequest req,
                                const MMUContext &ctx) const;
  static bool check_pmp(PhysicalRequest req, AccessType kind,
                        const MMUContext &ctx);
  PMAResponse check_pma(PhysicalRequest req) const;

private:
  static constexpr uint64_t RAM_BASE = PMAParams::RAM_BASE;
  static bool valid_pa(uint64_t addr) {
    return (addr >> MMUParams::PA_BITS) == 0;
  }
  TranslationResponse walk(TranslationRequest req, const MMUContext &ctx) const;
  bool read_pte(const PMP &protection, uint64_t addr, uint64_t *pte) const;
  MemoryService &ram;
};
