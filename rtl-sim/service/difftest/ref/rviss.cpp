/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/ref/ref.hpp"

#include <autoconf.h>

#ifdef CONFIG_DIFFTEST_RVISS
#include "model/mmu/params.hpp"
#include "service/difftest/ref/port.hpp"
#include "service/memory/memory.hpp"

#include <algorithm>
#include <cstring>
#include <stdexcept>

// RVISS has its own generated configuration and C types. They are private
// to this adapter; in particular, its StepResult is not the DUT's.
namespace rviss {
extern "C" {
#include <rviss/autoconf.h>

#include <cpu/interrupt.h>
#include <cpu/step.h>
#include <memory/ram.h>
}
} // namespace rviss

static_assert(rviss::CPU_PMP_ENTRIES == MMUParams::PMP_ENTRIES);
static_assert(sizeof(rviss::CsrState::pmp.pmpcfg) == MMUParams::PMP_ENTRIES);

struct Ref::Impl {
  explicit Impl(RefPort &port) : port(port) {}

  RefPort &port;
  rviss::CpuState cpu{};
  rviss::Ram ram{};
  rviss::MemObject storage{};

  // The pinned core has one process-wide region table. Each MMIO window
  // needs its own base because RVISS passes offsets to device callbacks.
  struct Device {
    RefPort &port;
    PMAParams::Window window;
  };
  Device devices[3]{{port, PMAParams::CLINT},
                    {port, PMAParams::PLIC},
                    {port, PMAParams::UART}};

  ~Impl() {
    if (ram.data) {
      rviss::mem_region_reset();
      rviss::ram_destroy(&ram);
    }
  }

  static bool read_ram(void *ctx, size_t offset, size_t len, uint8_t *data) {
    auto &mem = static_cast<Impl *>(ctx)->storage;
    return mem.read(mem.ctx, offset, len, data);
  }

  // RefPort reports invalid widths after the C callback returns.
  static uint64_t write_data(const uint8_t *data, size_t len) {
    return len <= sizeof(uint64_t) ? rviss::load_le_word(data, len) : 0;
  }

  static bool write_ram(void *ctx, size_t offset, size_t len,
                        const uint8_t *data) {
    auto &ref = *static_cast<Impl *>(ctx);
    bool ok = ref.storage.write(ref.storage.ctx, offset, len, data);
    ref.port.on_store(PMAParams::RAM_BASE + offset, len, write_data(data, len),
                      ok);
    return ok;
  }

  static bool read_device(void *ctx, size_t offset, size_t len, uint8_t *data) {
    auto &device = *static_cast<Device *>(ctx);
    uint64_t value;
    if (!device.port.mmio_read(device.window.base + offset, len, value))
      return false;
    rviss::store_le_word(data, len, value);
    return true;
  }

  static bool write_device(void *ctx, size_t offset, size_t len,
                           const uint8_t *data) {
    auto &device = *static_cast<Device *>(ctx);
    return device.port.mmio_write(device.window.base + offset, len,
                                  write_data(data, len));
  }
};

Ref::Ref(const Memory &memory, RefPort &port)
    : impl(std::make_unique<Impl>(port)) {
  if (rviss::mem_region_find(rviss::paddr_from_bits(PMAParams::RAM_BASE), 1))
    throw std::logic_error("RVISS reference already active");
  if (!rviss::ram_init(&impl->ram, memory.ram_bytes()))
    throw std::runtime_error("cannot allocate RVISS RAM");
  std::memcpy(impl->ram.data, memory.get_image(), memory.get_image_bytes());
  impl->storage = rviss::ram_object(&impl->ram);
  rviss::MemObject ram{"ram", impl.get(), Impl::read_ram, Impl::read_ram,
                       Impl::write_ram};
  if (!rviss::mem_region_add(rviss::paddr_from_bits(PMAParams::RAM_BASE),
                             impl->ram.size, rviss::PMA_MEMORY, &ram))
    throw std::runtime_error("cannot map RVISS RAM");
  for (auto &device : impl->devices) {
    rviss::MemObject mmio{"mmio", &device, Impl::read_device, nullptr,
                          Impl::write_device};
    if (!rviss::mem_region_add(rviss::paddr_from_bits(device.window.base),
                               device.window.size, rviss::PMA_MMIO, &mmio))
      throw std::runtime_error("cannot map RVISS MMIO");
  }
}

Ref::~Ref() = default;

void Ref::reset(uint64_t reset_pc) {
  rviss::cpu_reset(&impl->cpu, 0, rviss::vaddr_from_bits(reset_pc));
}

static StepEvent step_event(rviss::StepEvent event) {
  switch (event) {
  case rviss::STEP_RETIRED:
    return StepEvent::RETIRED;
  case rviss::STEP_EXCEPTION:
    return StepEvent::EXCEPTION;
  case rviss::STEP_INTERRUPT:
    return StepEvent::INTERRUPT;
  case rviss::STEP_WAITING:
    return StepEvent::WAITING;
  }
  throw std::logic_error("RVISS: unknown step event");
}

void Ref::set_inputs(const HartInputs &inputs) {
  auto line = [&](unsigned bit) { return (inputs.device_mip >> bit) & 1; };
  impl->cpu.inputs = {inputs.time, bool(line(3)), bool(line(7)), bool(line(11)),
                      bool(line(9))};
}

void Ref::step() {
  auto &cpu = impl->cpu;
  uint64_t pc = rviss::vaddr_bits(cpu.pc);
  auto step = rviss::riscv_step(&cpu);
  impl->port.on_event(pc, rviss::vaddr_bits(cpu.pc), step_event(step.event));
}

IsaState Ref::get_state() const {
  const auto &cpu = impl->cpu;
  const auto &csr = cpu.csr;
  IsaState state{};
  std::copy_n(cpu.gpr, 32, state.gpr);
  std::copy_n(cpu.fpr, 32, state.fpr);
  state.pc = rviss::vaddr_bits(cpu.pc);
  state.priv = cpu.priv;
  state.wfi_sleep = cpu.wfi_sleep;
  state.mcycle = csr.mcycle;
  state.minstret = csr.minstret;
  state.mcounteren = csr.mcounteren;
  state.scounteren = csr.scounteren;
  state.mcountinhibit = csr.mcountinhibit;
  state.menvcfg = csr.menvcfg;
  state.senvcfg = csr.senvcfg;
  // The storage excludes the derived SD bit and the supervisor alias.
  constexpr uint64_t FS = 3ull << 13;
  constexpr uint64_t SD = 1ull << 63;
  constexpr uint64_t SSTATUS = SD | (3ull << 32) | (3ull << 18) | FS | 0x122;
  state.mstatus = csr.mstatus | ((csr.mstatus & FS) == FS ? SD : 0);
  state.sstatus = state.mstatus & SSTATUS;
  state.mip = rviss::cpu_read_mip(&cpu);
  state.mepc = csr.mepc;
  state.sepc = csr.sepc;
  state.mtval = csr.mtval;
  state.stval = csr.stval;
  state.mtvec = csr.mtvec;
  state.stvec = csr.stvec;
  state.mcause = csr.mcause;
  state.scause = csr.scause;
  state.satp = csr.satp;
  state.mie = csr.mie;
  state.mscratch = csr.mscratch;
  state.sscratch = csr.sscratch;
  state.mideleg = csr.mideleg;
  state.medeleg = csr.medeleg;
  state.fcsr = csr.fcsr;
  return state;
}
#endif
