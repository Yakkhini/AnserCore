/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#include "model/mmu/mmu.hpp"

#include "service/memory/memory.hpp"

PMAResponse SoftMMU::check_pma(PhysicalRequest req) const {
  if (!req.bytes)
    return {};
  if (req.address >= RAM_BASE &&
      ram.contains(req.address - RAM_BASE, req.bytes))
    return {true, true, true, true, true};

#ifdef CONFIG_SOFT_BACKEND
  // Devices check register offsets and access widths within each window.
  if (PMAParams::CLINT.contains(req.address, req.bytes) ||
      PMAParams::PLIC.contains(req.address, req.bytes) ||
      PMAParams::UART.contains(req.address, req.bytes))
    return {false, true, true, false, false};
#endif
  return {};
}
