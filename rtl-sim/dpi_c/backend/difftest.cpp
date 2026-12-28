/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#if defined(CONFIG_SOFT_BACKEND) && defined(CONFIG_DIFFTEST)

#include "dpi_c/backend/difftest.hpp"

#include "model/backend/backend.hpp"
#include "model/backend/csr/csr.hpp"
#include "model/backend/encoding.hpp"
#include "service/difftest/difftest.hpp"

#include <algorithm>
#include <stdexcept>

namespace {

difftest::ArchState observe_state(const SoftBackend &backend) {
  auto source = backend.isa_state();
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
  // Two regular samples, one instruction or trap CSR, and both status views.
  writes.csr.reserve(5);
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
  bool status = step.status_changed || event.trap || step.fpr_write;
  if (auto addr = step.csr_write) {
    switch (*addr) {
    case CSR_MSTATUS:
    case CSR_SSTATUS:
      status = true;
      break;
    case CSR_FFLAGS:
    case CSR_FRM:
    case CSR_FCSR:
      observe(CSR_FCSR);
      status = true; // Floating-point state can also dirty mstatus.FS.
      break;
    case CSR_SIE:
      observe(CSR_MIE);
      break;
    case CSR_SIP:
    case CSR_MIP:
    case CSR_MINSTRET:
      break; // Already sampled above.
    default:
      observe(*addr);
    }
  }
  if (status) {
    observe(CSR_MSTATUS);
    observe(CSR_SSTATUS);
  }
}

} // namespace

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
  diff.check(event, [&backend] { return observe_state(backend); });
}

#endif
