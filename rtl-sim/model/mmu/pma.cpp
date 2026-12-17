/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "service/memory/memory.hpp"

PMAResponse SoftMMU::check_pma(PhysicalRequest req) const {
  // Only the configured RAM window is mapped on the current platform.
  if (!req.bytes || req.address < RAM_BASE || req.bytes > ram.ram_bytes() ||
      req.address - RAM_BASE > ram.ram_bytes() - req.bytes)
    return {};
  return {true, true, true, true, true};
}
