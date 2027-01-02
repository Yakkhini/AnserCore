/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/mmu/mmu.hpp"

#include "model/memory/memory.hpp"

#include <cstddef>
#include <iterator>
#include <sstream>
#include <stdexcept>

namespace {
constexpr uint64_t GRANULARITY = CONFIG_PMP_PMA_GRANULARITY_BYTES;
static_assert(CONFIG_SOC_RAM_BASE % GRANULARITY == 0,
              "RAM base must be 4 KiB aligned");

constexpr bool fits_pa(uint64_t base, uint64_t size) {
  constexpr uint64_t PA_LIMIT = 1ull << CONFIG_PA_BITS;
  return base < PA_LIMIT && size <= PA_LIMIT - base;
}

struct DeviceWindow {
  Device target;
  uint64_t base;
  uint64_t size;

  // Both ranges fit the physical address width; their ends are exclusive.
  constexpr bool overlaps(uint64_t start, uint64_t bytes) const {
    return base < start + bytes && start < base + size;
  }
};

constexpr DeviceWindow DEVICES[] = {
    {Device::CLINT, CONFIG_SOC_CLINT_BASE, CONFIG_SOC_CLINT_SIZE},
    {Device::PLIC, CONFIG_SOC_PLIC_BASE, CONFIG_SOC_PLIC_SIZE},
    {Device::UART, CONFIG_SOC_UART_BASE, CONFIG_SOC_UART_SIZE},
};

constexpr bool valid_device_map() {
  for (std::size_t i = 0; i < std::size(DEVICES); ++i) {
    const auto &device = DEVICES[i];
    if (!device.size || device.base % GRANULARITY ||
        device.size % GRANULARITY || !fits_pa(device.base, device.size))
      return false;
    for (std::size_t j = 0; j < i; ++j)
      if (device.overlaps(DEVICES[j].base, DEVICES[j].size))
        return false;
  }
  return true;
}

static_assert(valid_device_map(), "SoC device windows must be 4 KiB aligned, "
                                  "disjoint and within the PA width");
} // namespace

void SoftMMU::validate_ram_window(uint64_t bytes) {
  if (bytes % GRANULARITY)
    throw std::invalid_argument("--ram-size must be a multiple of 4 KiB");
  if (!fits_pa(CONFIG_SOC_RAM_BASE, bytes))
    throw std::invalid_argument(
        "--ram-size: RAM window exceeds MMU physical address width");

  for (const auto &device : DEVICES) {
    if (device.overlaps(CONFIG_SOC_RAM_BASE, bytes)) {
      std::ostringstream error;
      error << "--ram-size: RAM overlaps the device window at 0x" << std::hex
            << device.base;
      throw std::invalid_argument(error.str());
    }
  }
}

PMAResponse SoftMMU::check_pma(uint64_t pa) const {
  if (pa >= CONFIG_SOC_RAM_BASE && pa - CONFIG_SOC_RAM_BASE < ram.size())
    return {true, true, true, true, true};

  // Devices check register offsets and access widths within each window.
  for (const auto &device : DEVICES) {
    if (pa >= device.base && pa < device.base + device.size)
      return {false, true,  true,
              false, false, {device.target, pa - device.base}};
  }
  return {};
}
