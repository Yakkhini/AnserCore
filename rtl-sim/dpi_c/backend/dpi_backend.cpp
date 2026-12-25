/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#ifdef CONFIG_SOFT_BACKEND

#include "dpi_c/context.hpp"
#include "model/models.hpp"
#include "service/services.hpp"

#ifdef CONFIG_DIFFTEST_RVISS
#include "model/backend/encoding.hpp"
#include "service/difftest/difftest.hpp"

#include <algorithm>
#include <array>
#endif

#include <stdexcept>
#include <string>

namespace {
// FrontendExcept encoding, independent of the C++ enum values.
MMUFault decode_fault(unsigned char raw) {
  switch (raw) {
  case 0:
    return MMUFault::NONE;
  case 1:
    return MMUFault::PAGE;
  case 2:
    return MMUFault::ACCESS;
  default:
    throw std::invalid_argument("invalid fetch fault: " + std::to_string(raw));
  }
}

#ifdef CONFIG_DIFFTEST_RVISS
difftest::ArchState observe_state(const IsaState &source) {
  difftest::ArchState state{};
  std::copy_n(source.gpr, state.gpr.size(), state.gpr.begin());
  std::copy_n(source.fpr, state.fpr.size(), state.fpr.begin());
  state.pc = source.pc;
  state.priv = source.priv;
  state.minstret = source.minstret;
  state.mcounteren = source.mcounteren;
  state.scounteren = source.scounteren;
  state.mcountinhibit = source.mcountinhibit;
  state.menvcfg = source.menvcfg;
  state.senvcfg = source.senvcfg;
  state.mstatus = source.mstatus;
  state.sstatus = source.sstatus;
  state.mepc = source.mepc;
  state.sepc = source.sepc;
  state.mtval = source.mtval;
  state.stval = source.stval;
  state.mtvec = source.mtvec;
  state.stvec = source.stvec;
  state.mcause = source.mcause;
  state.scause = source.scause;
  state.satp = source.satp;
  state.mip = source.mip;
  state.mie = source.mie;
  state.mscratch = source.mscratch;
  state.sscratch = source.sscratch;
  state.mideleg = source.mideleg;
  state.medeleg = source.medeleg;
  state.fcsr = source.fcsr;
  state.pmpcfg = source.pmpcfg;
  state.pmpaddr = source.pmpaddr;
  return state;
}

// Adapt this single-retire source to the same independent observations as RTL.
void check_backend(DiffTest &diff, const SoftBackend &backend, StepEvent event,
                   uint64_t pc, uint32_t inst) {
  using namespace difftest;
  auto &accesses = backend.last_accesses();
  using Kind = DataAccess::Kind;
  for (const auto &access : accesses) {
    if (access.kind == Kind::STORE) {
      std::array<StoreEvent, 2> beats{};
      auto count = StoreEvent::split_write(access.address, access.bytes,
                                           access.data, beats);
      for (std::size_t i = 0; i < count; ++i)
        diff.on_store(beats[i]);
    } else if (access.kind != Kind::NONE) {
      auto kind = access.kind == Kind::MMIO_READ ? MmioAccess::Kind::READ
                                                 : MmioAccess::Kind::WRITE;
      diff.on_mmio(
          {kind, access.address, access.bytes, access.data, access.success});
    }
  }

  auto inputs = backend.last_inputs();
  auto line = [&](unsigned bit) {
    return bool((inputs.device_mip >> bit) & 1);
  };
  diff.set_inputs({inputs.time, line(backend::MSI), line(backend::MTI),
                   line(backend::MEI), line(backend::SEI)});
  auto state = observe_state(backend.isa_state());
  if (event == StepEvent::RETIRED) {
    InstrCommit commit{true, pc, (inst & 3) == 3 ? inst : inst & 0xffff};
    diff.check(&commit, 1, {}, state);
  } else {
    uint64_t cause = state.priv == 3 ? state.mcause : state.scause;
    if (bool(cause >> 63) != (event == StepEvent::INTERRUPT))
      throw std::logic_error("SoftBackend: trap disagrees with cause");
    diff.check(nullptr, 0, {true, pc, cause}, state);
  }
}
#endif
} // namespace

extern "C" void backend_reset(DpiLong reset_pc) {
  DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    backend.reset(reset_pc);
#ifdef CONFIG_DIFFTEST_RVISS
    if (auto &diff = dpi.services.difftest) {
#ifdef CONFIG_SOFT_BACKEND_SV48
      throw std::invalid_argument("--difftest: RVISS supports up to Sv39");
#else
      diff->reset(reset_pc, observe_state(backend.isa_state()));
#endif
    }
#endif
  });
}

// A wakeup sample belongs to the next step: it can trap or resume execution.
extern "C" unsigned char backend_tick_wfi() {
  return DPIContext::invoke(
      __func__, [](DPIContext &dpi) { return dpi.models.backend.tick_wfi(); });
}

// Call once per accepted frontend slot. Both addresses are byte addresses;
// on a fetch fault, fault_addr identifies the faulting halfword. Return 1
// when the frontend needs to sample backend_mmu_control again.
extern "C" unsigned char
backend_step(DpiLong pc, unsigned int inst, unsigned char fetch_fault,
             DpiLong fault_addr, DpiLong *next_pc, unsigned char *taken,
             unsigned char *flush, unsigned char *fencei,
             unsigned char *sleeping) {
  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    auto step = backend.step({pc, inst, decode_fault(fetch_fault), fault_addr});
    if (step.event == StepEvent::RETIRED)
      dpi.services.watchdog.on_retire(pc);
#ifdef CONFIG_DIFFTEST_RVISS
    if (auto &diff = dpi.services.difftest;
        diff && step.event != StepEvent::WAITING)
      check_backend(*diff, backend, step.event, pc, inst);
#endif
    return step;
  });
  *next_pc = result.next_pc;
  *taken = result.taken;
  *flush = result.flush;
  *fencei = result.fencei;
  *sleeping = result.sleeping;
  return result.refresh_mmu;
}

// Fixed-size unpacked arrays in mmu_req order: pmpcfg0, pmpcfg2 and
// pmpaddr0..15.
extern "C" void backend_mmu_control(unsigned char *privilege, DpiLong *mstatus,
                                    DpiLong *satp, DpiLong pmpcfg[2],
                                    DpiLong pmpaddr[16]) {
  static_assert(MMUParams::PMP_ENTRIES <= 16,
                "MMU DPI supplies only pmpaddr0 through pmpaddr15");
  auto control = DPIContext::invoke(__func__, [](DPIContext &dpi) {
    return dpi.models.backend.mmu_control();
  });
  *privilege = static_cast<unsigned char>(control.privilege);
  *mstatus = control.mstatus;
  *satp = control.satp;
  for (unsigned i = 0; i < 2; ++i)
    pmpcfg[i] = i < control.pmpcfg.size() ? control.pmpcfg[i] : 0;
  for (unsigned i = 0; i < 16; ++i)
    pmpaddr[i] = i < control.pmpaddr.size() ? control.pmpaddr[i] : 0;
}

#endif
