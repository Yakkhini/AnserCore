/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/types.hpp"

class Memory;

class SoftMMU {
public:
  // The SoC validates the RAM window before allocating its backing storage.
  static void validate_ram_window(uint64_t bytes);
  explicit SoftMMU(const Memory &ram) : ram(ram) {}

  // Translation checks the PA width, including Bare and M-mode accesses.
  TranslationResponse translate(TranslationRequest req,
                                const MMUContext &ctx) const;

  // Callers must keep each access within one aligned 4 KiB region.
  static bool check_pmp(uint64_t pa, AccessType kind, const MMUContext &ctx);
  PMAResponse check_pma(uint64_t pa) const;

private:
  static bool valid_pa(uint64_t addr) { return (addr >> CONFIG_PA_BITS) == 0; }
  TranslationResponse walk(TranslationRequest req, const MMUContext &ctx) const;
  bool read_pte(const PMP &protection, uint64_t addr, uint64_t *pte) const;
  const Memory &ram;
};
