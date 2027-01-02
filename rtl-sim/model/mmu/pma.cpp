/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "model/memory/memory.hpp"

namespace {
struct DeviceWindow {
  Device target;
  uint64_t base;
  uint64_t size;
};

constexpr DeviceWindow DEVICES[] = {
    {Device::CLINT, CONFIG_SOC_CLINT_BASE, CONFIG_SOC_CLINT_SIZE},
    {Device::PLIC, CONFIG_SOC_PLIC_BASE, CONFIG_SOC_PLIC_SIZE},
    {Device::UART, CONFIG_SOC_UART_BASE, CONFIG_SOC_UART_SIZE},
};
} // namespace

PMAResponse SoftMMU::check_pma(PhysicalRequest req) const {
  if (!req.bytes)
    return {};
  if (req.address >= CONFIG_SOC_RAM_BASE &&
      ram.contains(req.address - CONFIG_SOC_RAM_BASE, req.bytes))
    return {true, true, true, true, true};

  // Devices check register offsets and access widths within each window.
  for (const auto &device : DEVICES) {
    if (req.within(device.base, device.size))
      return {false, true,  true,
              false, false, {device.target, req.address - device.base}};
  }
  return {};
}
