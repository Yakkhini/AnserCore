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

#include <optional>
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
} // namespace

extern "C" void backend_reset(DpiLong reset_pc) {
  DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    backend.reset(reset_pc);
#ifdef CONFIG_DIFFTEST_RVISS
    if (auto &diff = dpi.services.difftest)
      diff->reset(reset_pc, backend.isa_state());
#endif
  });
}

// A wakeup sample belongs to the next step: it can trap or resume execution.
extern "C" unsigned char backend_tick_wfi() {
  return DPIContext::invoke(__func__, [](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    bool waiting = backend.tick_wfi();
#ifdef CONFIG_DIFFTEST_RVISS
    if (waiting && dpi.services.difftest)
      dpi.services.difftest->check_wait(backend.last_inputs(),
                                        backend.isa_state());
#endif
    return waiting;
  });
}

// Call once per accepted frontend slot. Both addresses are byte addresses;
// on a fetch fault, fault_addr identifies the faulting halfword.
extern "C" void backend_step(DpiLong pc, unsigned int inst,
                             unsigned char fetch_fault, DpiLong fault_addr,
                             DpiLong *next_pc, unsigned char *taken,
                             unsigned char *flush, unsigned char *fencei,
                             unsigned char *sleeping) {
  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto &backend = dpi.models.backend;
    auto step = backend.step({pc, inst, decode_fault(fetch_fault), fault_addr});
    if (step.event == StepEvent::RETIRED)
      dpi.services.watchdog.on_retire(pc);
#ifdef CONFIG_DIFFTEST_RVISS
    if (auto &diff = dpi.services.difftest) {
      auto state = backend.isa_state();
      if (step.event == StepEvent::WAITING) {
        diff->check_wait(backend.last_inputs(), state);
        return step;
      }
      TraceSlot trace{true, pc, step.next_pc, std::nullopt,
                      step.event != StepEvent::RETIRED};
      if (step.event != StepEvent::INTERRUPT && !fetch_fault)
        trace.insn = (inst & 3) == 3 ? inst : inst & 0xffff;
      if (trace.event(state) != step.event)
        throw std::logic_error("SoftBackend: trap disagrees with cause");
      DutSample sample{trace, backend.last_inputs(), backend.last_access()};
      diff->check(&sample, 1, state);
    }
#endif
    return step;
  });
  *next_pc = result.next_pc;
  *taken = result.taken;
  *flush = result.flush;
  *fencei = result.fencei;
  *sleeping = result.sleeping;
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
