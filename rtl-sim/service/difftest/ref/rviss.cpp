/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/ref/ref.hpp"

#include "service/difftest/ref/port.hpp"

#include <algorithm>
#include <cstring>
#include <stdexcept>
#include <vector>

// Keep RVISS configuration and C types private to this adapter.
namespace rviss {
extern "C" {
#include <rviss/autoconf.h>

#include <cpu/interrupt.h>
#include <cpu/step.h>
#include <memory/ram.h>
}
} // namespace rviss

static_assert(rviss::CPU_PMP_ENTRIES == difftest::ArchState::PMP_ENTRIES,
              "RVISS and DiffTest must expose the same number of PMP entries");
static_assert(sizeof(rviss::CsrState::pmp.pmpcfg) == rviss::CPU_PMP_ENTRIES,
              "RVISS must expose one configuration byte per PMP entry");

struct Ref::Impl {
  Impl(RefPort &port, uint64_t ram_base) : port(port), ram_base(ram_base) {}

  // RVISS uses a process-wide region table, even for disjoint RAM ranges.
  inline static bool active = false;
  RefPort &port;
  uint64_t ram_base;
  rviss::CpuState cpu{};
  rviss::Ram ram{};
  rviss::MemObject storage{};

  struct Device {
    RefPort &port;
    uint64_t base;
  };
  std::vector<Device> devices;

  ~Impl() {
    if (ram.data) {
      rviss::mem_region_reset();
      rviss::ram_destroy(&ram);
      active = false;
    }
  }

  static bool read_ram(void *ctx, size_t offset, size_t len, uint8_t *data) {
    auto &mem = static_cast<Impl *>(ctx)->storage;
    return mem.read(mem.ctx, offset, len, data);
  }

  // Keep malformed transfers from overrunning the scalar staging word.
  static uint64_t write_data(const uint8_t *data, size_t len) {
    return len <= sizeof(uint64_t) ? rviss::load_le_word(data, len) : 0;
  }

  static bool write_ram(void *ctx, size_t offset, size_t len,
                        const uint8_t *data) {
    auto &ref = *static_cast<Impl *>(ctx);
    bool ok = ref.storage.write(ref.storage.ctx, offset, len, data);
    if (ok)
      ref.port.on_store(ref.ram_base + offset, len, write_data(data, len));
    return ok;
  }

  static bool read_device(void *ctx, size_t offset, size_t len, uint8_t *data) {
    auto &device = *static_cast<Device *>(ctx);
    uint64_t value;
    if (!device.port.mmio_read(device.base + offset, len, value))
      return false;
    rviss::store_le_word(data, len, value);
    return true;
  }

  static bool write_device(void *ctx, size_t offset, size_t len,
                           const uint8_t *data) {
    auto &device = *static_cast<Device *>(ctx);
    return device.port.mmio_write(device.base + offset, len,
                                  write_data(data, len));
  }
};

Ref::Ref(const difftest::RefConfig &config, RefPort &port)
    : impl(std::make_unique<Impl>(port, config.ram.base)) {
  if (Impl::active)
    throw std::logic_error("RVISS reference already active");
  if (!config.ram.size || config.image_bytes > config.ram.size ||
      (config.image_bytes && !config.image))
    throw std::invalid_argument("invalid RVISS RAM size or initial image");
  if (!rviss::ram_init(&impl->ram, config.ram.size))
    throw std::runtime_error("cannot allocate RVISS RAM");
  Impl::active = true;
  if (config.image_bytes)
    std::memcpy(impl->ram.data, config.image, config.image_bytes);
  impl->storage = rviss::ram_object(&impl->ram);
  rviss::MemObject ram{"ram", impl.get(), Impl::read_ram, Impl::read_ram,
                       Impl::write_ram};
  if (!rviss::mem_region_add(rviss::paddr_from_bits(config.ram.base),
                             config.ram.size, rviss::PMA_MEMORY, &ram))
    throw std::runtime_error("cannot map RVISS RAM");

  // Registered callbacks retain the address of each device.
  impl->devices.reserve(config.mmio.size());
  for (auto region : config.mmio) {
    impl->devices.push_back({port, region.base});
    rviss::MemObject mmio{"mmio", &impl->devices.back(), Impl::read_device,
                          nullptr, Impl::write_device};
    if (!rviss::mem_region_add(rviss::paddr_from_bits(region.base), region.size,
                               rviss::PMA_MMIO, &mmio))
      throw std::runtime_error("cannot map RVISS MMIO");
  }
}

Ref::~Ref() = default;

void Ref::reset(uint64_t reset_pc) {
  rviss::cpu_reset(&impl->cpu, 0, rviss::vaddr_from_bits(reset_pc));
}

void Ref::set_inputs(const difftest::ExternalInputs &inputs) {
  impl->cpu.inputs = {inputs.time, inputs.msip, inputs.mtip, inputs.meip,
                      inputs.seip};
}

void Ref::step() {
  if (rviss::riscv_step(&impl->cpu).event == rviss::STEP_WAITING)
    throw std::runtime_error("DiffTest: RVISS still waiting in WFI");
}

uint64_t Ref::pc() const { return rviss::vaddr_bits(impl->cpu.pc); }

difftest::ArchState Ref::get_state() const {
  const auto &cpu = impl->cpu;
  const auto &csr = cpu.csr;
  difftest::ArchState state{};
  std::copy_n(cpu.gpr, state.gpr.size(), state.gpr.begin());
  std::copy_n(cpu.fpr, state.fpr.size(), state.fpr.begin());
  state.pc = pc();
  state.priv = cpu.priv;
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
  for (unsigned i = 0; i < state.pmpcfg.size(); ++i)
    state.pmpcfg[i] = rviss::load_le_word(&csr.pmp.pmpcfg[8 * i], 8);
  std::copy_n(csr.pmp.pmpaddr, state.pmpaddr.size(), state.pmpaddr.begin());
  return state;
}
