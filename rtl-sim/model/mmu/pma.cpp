/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "service/memory/memory.hpp"

PMAResponse SoftMMU::check_pma(PhysicalRequest req) const {
  if (!req.bytes)
    return {};
  if (req.address >= RAM_BASE &&
      ram.contains(req.address - RAM_BASE, req.bytes))
    return {true, true, true, true, true};

  // Devices check register offsets and access widths within each window.
  for (auto window : PMAParams::MMIO)
    if (window.contains(req.address, req.bytes))
      return {false, true, true, false, false};
  return {};
}
