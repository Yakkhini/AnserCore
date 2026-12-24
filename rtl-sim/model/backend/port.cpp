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
#include "model/mmu/mmu.hpp"
#include "service/memory/memory.hpp"

#include <stdexcept>

namespace backend {

HartInputs HartPort::tick() {
  constexpr unsigned UART_SOURCE = 10;
  constexpr unsigned MACHINE_CONTEXT = 0;
  constexpr unsigned SUPERVISOR_CONTEXT = 1;

  clear_access();
  clint.tick();
  uart.tick();
  if (uart.irq_pending())
    plic.set_source(UART_SOURCE);
  plic.tick();

  uint64_t device_mip = (uint64_t{clint.software_pending()} << MSI) |
                        (uint64_t{clint.timer_pending()} << MTI) |
                        (uint64_t{plic.irq_pending(MACHINE_CONTEXT)} << MEI) |
                        (uint64_t{plic.irq_pending(SUPERVISOR_CONTEXT)} << SEI);
  return {clint.time(), device_mip};
}

// Translate and check the entire access before allowing any side effects.
ExecResult HartPort::resolve(const HartState &hart, uint64_t addr,
                             unsigned size, bool store, uint64_t &pa) const {
  if (addr & (size - 1))
    return exec_fault(store ? EXC_STORE_MISALIGNED : EXC_LOAD_MISALIGNED, addr);
  auto kind = store ? AccessType::STORE : AccessType::LOAD;
  auto ctx = hart.mmu_context();
  auto translated = mmu.translate({addr, kind}, ctx);
  if (translated.fault == MMUFault::PAGE)
    return exec_fault(store ? EXC_STORE_PAGE : EXC_LOAD_PAGE, addr);

  pa = translated.physical_address;
  PhysicalRequest req{pa, size};
  auto cause = store ? EXC_STORE_ACCESS : EXC_LOAD_ACCESS;
  if (translated.fault == MMUFault::ACCESS ||
      !SoftMMU::check_pmp(req, kind, ctx))
    return exec_fault(cause, addr);
  auto pma = mmu.check_pma(req);
  if (!(store ? pma.store : pma.load))
    return exec_fault(cause, addr);

  ExecResult result;
  result.mmio = !pma.memory;
  return result;
}

// Only called for device windows accepted by PMA.
bool HartPort::access_device(uint64_t pa, unsigned size, bool store,
                             uint64_t &data) {
  auto transfer = [&](auto &device, PMAParams::Window window) {
    if (!window.contains(pa, size))
      return false;
    uint64_t offset = pa - window.base;
    return store ? device.write(offset, size, data)
                 : device.read(offset, size, data);
  };
  bool ok = transfer(clint, PMAParams::CLINT) ||
            transfer(plic, PMAParams::PLIC) || transfer(uart, PMAParams::UART);
  // A rejected read has no data. Never read a device again for observation.
  access = {store ? DataAccess::Kind::MMIO_WRITE : DataAccess::Kind::MMIO_READ,
            pa, size, (store || ok) ? data : 0, ok};
  return ok;
}

uint64_t HartPort::read_ram(uint64_t pa, unsigned size) const {
  uint64_t value = 0;
  if (!memory.read(pa - PMAParams::RAM_BASE, size, &value))
    throw std::logic_error("RAM read outside the range accepted by PMA");
  return value;
}

void HartPort::write_ram(uint64_t pa, unsigned size, uint64_t value) {
  if (!memory.write(pa - PMAParams::RAM_BASE, size, &value))
    throw std::logic_error("RAM write outside the range accepted by PMA");
  access = {DataAccess::Kind::STORE, pa, size, value, true};
}

ExecResult HartPort::load(const HartState &hart, uint64_t addr, unsigned size,
                          uint64_t &value) {
  uint64_t pa;
  auto result = resolve(hart, addr, size, false, pa);
  if (result.fault)
    return result;
  if (!result.mmio)
    value = read_ram(pa, size);
  else if (!access_device(pa, size, false, value))
    return exec_fault(EXC_LOAD_ACCESS, addr);
  return result;
}

ExecResult HartPort::store(HartState &hart, uint64_t addr, unsigned size,
                           uint64_t value) {
  uint64_t pa;
  auto result = resolve(hart, addr, size, true, pa);
  if (result.fault)
    return result;
  if (!result.mmio)
    write_ram(pa, size, value);
  else if (!access_device(pa, size, true, value))
    return exec_fault(EXC_STORE_ACCESS, addr);
  hart.lr.valid = false;
  return result;
}

ExecResult HartPort::atomic_address(const HartState &hart, uint64_t addr,
                                    unsigned size, bool store,
                                    uint64_t &pa) const {
  auto result = resolve(hart, addr, size, store, pa);
  if (result.mmio)
    return exec_fault(store ? EXC_STORE_ACCESS : EXC_LOAD_ACCESS, addr);
  return result;
}

} // namespace backend
