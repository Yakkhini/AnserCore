/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/port.hpp"

#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"
#include "model/device/clint.hpp"
#include "model/device/plic.hpp"
#include "model/device/uart.hpp"
#include "model/memory/memory.hpp"
#include "model/mmu/mmu.hpp"

#include <stdexcept>

namespace backend {

void HartPort::tick_devices() {
  clint.tick();
  uart.tick();
  if (uart.irq_pending())
    plic.set_source(CONFIG_SOC_UART_IRQ);
  plic.tick();
}

HartInputs HartPort::inputs() const {
  constexpr unsigned MACHINE_CONTEXT = 0;
  constexpr unsigned SUPERVISOR_CONTEXT = 1;

  uint64_t device_mip = (uint64_t{clint.software_pending()} << MSI) |
                        (uint64_t{clint.timer_pending()} << MTI) |
                        (uint64_t{plic.irq_pending(MACHINE_CONTEXT)} << MEI) |
                        (uint64_t{plic.irq_pending(SUPERVISOR_CONTEXT)} << SEI);
  return {clint.time(), device_mip};
}

struct HartPort::Address {
  uint64_t pa;
  DeviceAddress device;
};

// Translate and check the entire access before allowing any side effects.
ExecResult HartPort::resolve(const HartState &hart, uint64_t addr,
                             unsigned size, bool store,
                             Address &address) const {
  if (addr & (size - 1))
    return exec_fault(store ? EXC_STORE_MISALIGNED : EXC_LOAD_MISALIGNED, addr);
  auto kind = store ? AccessType::STORE : AccessType::LOAD;
  auto ctx = hart.mmu_context();
  auto translated = mmu.translate({addr, kind}, ctx);
  if (translated.fault == MMUFault::PAGE)
    return exec_fault(store ? EXC_STORE_PAGE : EXC_LOAD_PAGE, addr);

  PhysicalRequest req{translated.physical_address, size};
  auto cause = store ? EXC_STORE_ACCESS : EXC_LOAD_ACCESS;
  if (translated.fault == MMUFault::ACCESS ||
      !SoftMMU::check_pmp(req, kind, ctx))
    return exec_fault(cause, addr);
  auto pma = mmu.check_pma(req);
  if (!(store ? pma.store : pma.load))
    return exec_fault(cause, addr);

  address = {req.address, pma.device};
  ExecResult result;
  result.mmio = !pma.memory;
  return result;
}

// Only called for device windows accepted by PMA.
bool HartPort::access_device(DeviceAddress device, unsigned size, bool store,
                             uint64_t &data) {
  auto access = [&](auto &model) {
    return store ? model.write(device.offset, size, data)
                 : model.read(device.offset, size, data);
  };
  switch (device.target) {
  case Device::CLINT:
    return access(clint);
  case Device::PLIC:
    return access(plic);
  case Device::UART:
    return access(uart);
  case Device::NONE:
    return false;
  }
  return false;
}

uint64_t HartPort::read_ram(uint64_t pa, unsigned size) const {
  uint64_t value = 0;
  if (!memory.read(pa - CONFIG_SOC_RAM_BASE, size, &value))
    throw std::logic_error("RAM read outside the range accepted by PMA");
  return value;
}

void HartPort::write_ram(uint64_t pa, unsigned size, uint64_t value) {
  if (!memory.write(pa - CONFIG_SOC_RAM_BASE, size, &value))
    throw std::logic_error("RAM write outside the range accepted by PMA");
}

ExecResult HartPort::load(const HartState &hart, uint64_t addr, unsigned size,
                          uint64_t &value) {
  Address address;
  auto result = resolve(hart, addr, size, false, address);
  if (result.fault)
    return result;
  if (!result.mmio)
    value = read_ram(address.pa, size);
  else if (!access_device(address.device, size, false, value))
    return exec_fault(EXC_LOAD_ACCESS, addr);
  return result;
}

ExecResult HartPort::store(HartState &hart, uint64_t addr, unsigned size,
                           uint64_t value) {
  Address address;
  auto result = resolve(hart, addr, size, true, address);
  if (result.fault)
    return result;
  if (!result.mmio)
    write_ram(address.pa, size, value);
  else if (!access_device(address.device, size, true, value))
    return exec_fault(EXC_STORE_ACCESS, addr);
  hart.lr.valid = false;
  return result;
}

ExecResult HartPort::atomic_address(const HartState &hart, uint64_t addr,
                                    unsigned size, bool store,
                                    uint64_t &pa) const {
  Address address;
  auto result = resolve(hart, addr, size, store, address);
  if (result.fault)
    return result;
  if (result.mmio)
    return exec_fault(store ? EXC_STORE_ACCESS : EXC_LOAD_ACCESS, addr);
  pa = address.pa;
  return result;
}

} // namespace backend
