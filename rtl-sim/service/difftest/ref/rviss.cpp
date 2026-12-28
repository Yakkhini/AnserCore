/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/ref/ref.hpp"

#include "service/difftest/ref/port.hpp"

#include <algorithm>
#include <cstring>
#include <iterator>
#include <stdexcept>
#include <vector>

// Keep RVISS configuration and C types private to this adapter.
namespace rviss {
extern "C" {
#include <cpu/interrupt.h>
#include <cpu/step.h>
#include <memory/ram.h>
}
} // namespace rviss

static_assert(rviss::CPU_PMP_ENTRIES == difftest::CsrState::PMP_ENTRIES,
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
  if (config.max_va_bits > 39)
    throw std::invalid_argument("--difftest: RVISS supports up to Sv39");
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

  rviss::cpu_reset(&impl->cpu, 0, rviss::vaddr_from_bits(config.reset_pc));
}

Ref::~Ref() = default;

void Ref::set_inputs(const difftest::ExternalInputs &inputs) {
  impl->cpu.inputs = {inputs.time, inputs.msip, inputs.mtip, inputs.meip,
                      inputs.seip};
}

void Ref::step() {
  auto &cpu = impl->cpu;
  auto event = rviss::riscv_step(&cpu).event;
  switch (event) {
  case rviss::STEP_RETIRED:
    impl->port.on_retire();
    return;
  case rviss::STEP_EXCEPTION:
  case rviss::STEP_INTERRUPT: {
    auto epc = cpu.priv == 3 ? cpu.csr.mepc : cpu.csr.sepc;
    auto cause = cpu.priv == 3 ? cpu.csr.mcause : cpu.csr.scause;
    if ((cpu.priv != 3 && cpu.priv != 1) ||
        bool(cause >> 63) != (event == rviss::STEP_INTERRUPT))
      throw std::logic_error("RVISS: inconsistent trap state");
    impl->port.on_trap(epc, cause);
    return;
  }
  case rviss::STEP_WAITING:
    throw std::runtime_error("DiffTest: RVISS still waiting in WFI");
  }
}

uint64_t Ref::pc() const { return rviss::vaddr_bits(impl->cpu.pc); }

uint64_t Ref::privilege() const { return impl->cpu.priv; }

uint64_t Ref::gpr(unsigned index) const {
  if (index >= std::size(impl->cpu.gpr))
    throw std::out_of_range("DiffTest: invalid GPR index");
  return impl->cpu.gpr[index];
}

uint64_t Ref::fpr(unsigned index) const {
  if (index >= std::size(impl->cpu.fpr))
    throw std::out_of_range("DiffTest: invalid FPR index");
  return impl->cpu.fpr[index];
}

bool Ref::read_memory(uint64_t pa, std::size_t bytes, void *data) const {
  auto &mem = impl->storage;
  return data && pa >= impl->ram_base && pa - impl->ram_base < impl->ram.size &&
         mem.peek(mem.ctx, pa - impl->ram_base, bytes,
                  static_cast<uint8_t *>(data));
}

bool Ref::write_memory(uint64_t pa, std::size_t bytes, const void *data) {
  auto &mem = impl->storage;
  return data && pa >= impl->ram_base && pa - impl->ram_base < impl->ram.size &&
         mem.write(mem.ctx, pa - impl->ram_base, bytes,
                   static_cast<const uint8_t *>(data));
}

// The core reports only the event kind. Refetching could read modified code.
std::optional<uint32_t> Ref::instruction() const { return std::nullopt; }

namespace {

uint64_t read_mstatus(const rviss::CpuState &cpu) {
  // The storage excludes SD, which is derived from FS on this hart.
  constexpr uint64_t FS = 3ull << 13;
  constexpr uint64_t SD = 1ull << 63;
  auto status = cpu.csr.mstatus;
  return status | ((status & FS) == FS ? SD : 0);
}

uint64_t read_sstatus(const rviss::CpuState &cpu) {
  constexpr uint64_t SSTATUS =
      (1ull << 63) | (3ull << 32) | (3ull << 18) | (3ull << 13) | 0x122;
  return read_mstatus(cpu) & SSTATUS;
}

uint64_t read_mip(const rviss::CpuState &cpu) {
  return rviss::cpu_read_mip(&cpu);
}

uint64_t read_pmpcfg(const rviss::CpuState &cpu, unsigned word) {
  return rviss::load_le_word(&cpu.csr.pmp.pmpcfg[8 * word], 8);
}

} // namespace

std::optional<uint64_t> Ref::csr(uint16_t addr) const {
  const auto &cpu = impl->cpu;
  switch (addr) {
#define DIFFTEST_CSR(id, name, mask)                                           \
  case id:                                                                     \
    return cpu.csr.name;
#define DIFFTEST_DERIVED_CSR(id, name, mask)                                   \
  case id:                                                                     \
    return read_##name(cpu);
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  case 0x3a0:
  case 0x3a2:
    return read_pmpcfg(cpu, (addr - 0x3a0) / 2);
  default:
    if (addr >= 0x3b0 && addr < 0x3b0 + rviss::CPU_PMP_ENTRIES)
      return cpu.csr.pmp.pmpaddr[addr - 0x3b0];
    return std::nullopt;
  }
}

difftest::ArchState Ref::get_state() const {
  const auto &cpu = impl->cpu;
  difftest::ArchState state{};
  std::copy_n(cpu.gpr, state.gpr.size(), state.gpr.begin());
  std::copy_n(cpu.fpr, state.fpr.size(), state.fpr.begin());
  state.pc = pc();
  state.priv = cpu.priv;
#define DIFFTEST_CSR(id, name, mask) state.csr.name = cpu.csr.name;
#define DIFFTEST_DERIVED_CSR(id, name, mask) state.csr.name = read_##name(cpu);
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  for (unsigned i = 0; i < state.csr.pmpcfg.size(); ++i)
    state.csr.pmpcfg[i] = read_pmpcfg(cpu, i);
  std::copy_n(cpu.csr.pmp.pmpaddr, state.csr.pmpaddr.size(),
              state.csr.pmpaddr.begin());
  return state;
}
