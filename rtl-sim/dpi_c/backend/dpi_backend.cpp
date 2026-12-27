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

#ifdef CONFIG_DIFFTEST
#include "model/backend/csr/csr.hpp"
#include "model/backend/encoding.hpp"
#include "service/difftest/difftest.hpp"

#include <algorithm>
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

#ifdef CONFIG_DIFFTEST
difftest::ArchState observe_state(const IsaState &source) {
  difftest::ArchState state{};
  std::copy_n(source.gpr, state.gpr.size(), state.gpr.begin());
  std::copy_n(source.fpr, state.fpr.size(), state.fpr.begin());
  state.pc = source.pc;
  state.priv = source.priv;
#define DIFFTEST_CSR(addr, name, mask) state.csr.name = source.name;
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  state.csr.pmpcfg = source.pmpcfg;
  state.csr.pmpaddr = source.pmpaddr;
  return state;
}

void observe_writes(difftest::TraceEvent &event, const SoftBackend &dut,
                    const StepResult &step) {
  using namespace backend;
  auto &writes = event.writes;
  if (auto rd = step.gpr_write)
    writes.gpr = difftest::RegisterWrite{*rd, dut.gpr(*rd)};
  if (auto rd = step.fpr_write)
    writes.fpr = difftest::RegisterWrite{*rd, dut.fpr(*rd)};

  auto observe = [&](uint16_t addr) {
    writes.csr.push_back({addr, dut.csr(addr)});
  };
  // Retirement and external interrupt inputs can update these on any step.
  writes.csr.reserve(2);
  observe(CSR_MINSTRET);
  observe(CSR_MIP);
  if (step.event != StepEvent::RETIRED) {
    bool machine = dut.privilege() == PrivilegeMode::MACHINE;
    event.trap = difftest::Trap{dut.csr(machine ? CSR_MEPC : CSR_SEPC),
                                dut.csr(machine ? CSR_MCAUSE : CSR_SCAUSE)};
    observe(machine ? CSR_MTVAL : CSR_STVAL);
    if (bool(event.trap->cause >> 63) != (step.event == StepEvent::INTERRUPT))
      throw std::logic_error("SoftBackend: trap disagrees with cause");
  }

  // Fold aliases into the observed CSRs, including same-value writes.
  bool status = step.status_changed || event.trap.has_value();
  bool fp = step.fcsr_changed;
  if (auto addr = step.csr_write) {
    if (*addr == CSR_MSTATUS || *addr == CSR_SSTATUS)
      status = true;
    else if (*addr == CSR_FFLAGS || *addr == CSR_FRM || *addr == CSR_FCSR)
      fp = true;
    else if (*addr != CSR_SIP && *addr != CSR_MIP && *addr != CSR_MINSTRET)
      observe(*addr == CSR_SIE ? CSR_MIE : *addr);
  }
  if (status) {
    observe(CSR_MSTATUS);
    observe(CSR_SSTATUS);
  }
  if (fp)
    observe(CSR_FCSR);
}

void check_backend(DiffTest &diff, const SoftBackend &backend,
                   const StepRequest &request, const StepResult &step,
                   PrivilegeMode mode) {
  using namespace difftest;
  TraceEvent event{{request.pc, step.next_pc, static_cast<uint64_t>(mode)}};
  if (step.event != StepEvent::INTERRUPT &&
      request.fetch_fault == MMUFault::NONE)
    event.execution.insn =
        (request.inst & 3) == 3 ? request.inst : request.inst & 0xffff;

  observe_writes(event, backend, step);

  using Kind = DataAccess::Kind;
  for (const auto &access : backend.last_accesses()) {
    if (access.kind == Kind::STORE) {
      event.memory.stores.push_back(
          {access.address, access.bytes, access.data});
    } else if (access.kind != Kind::NONE) {
      if (event.memory.mmio)
        throw std::logic_error("SoftBackend: multiple MMIO responses");
      auto kind = access.kind == Kind::MMIO_READ ? MmioAccess::Kind::READ
                                                 : MmioAccess::Kind::WRITE;
      event.memory.mmio = MmioAccess{kind, access.address, access.bytes,
                                     access.data, access.success};
    }
  }

  auto inputs = backend.last_inputs();
  auto line = [&](unsigned bit) {
    return bool((inputs.device_mip >> bit) & 1);
  };
  diff.set_inputs({inputs.time, line(backend::MSI), line(backend::MTI),
                   line(backend::MEI), line(backend::SEI)});
  if (diff.needs_snapshot()) {
    auto state = observe_state(backend.isa_state());
    diff.check(event, &state);
  } else {
    diff.check(event);
  }
}
#endif
} // namespace

extern "C" void backend_reset(DpiLong reset_pc) {
  DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    backend.reset(reset_pc);
#ifdef CONFIG_DIFFTEST
    if (auto &diff = dpi.services.difftest)
      diff->reset(reset_pc, observe_state(backend.isa_state()));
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
    StepRequest request{pc, inst, decode_fault(fetch_fault), fault_addr};
#ifdef CONFIG_DIFFTEST
    auto &diff = dpi.services.difftest;
    // Traps and xRET can change privilege before we sample the final state.
    auto mode = backend.privilege();
#endif
    auto step = backend.step(request);
    if (step.event == StepEvent::RETIRED)
      dpi.services.watchdog.on_retire(pc);
#ifdef CONFIG_DIFFTEST
    if (diff && step.event != StepEvent::WAITING)
      check_backend(*diff, backend, request, step, mode);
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
