/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/backend.hpp"

#include "model/backend/csr/csr.hpp"
#include "model/backend/csr/internal.hpp"
#include "model/backend/decode.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"
#include "model/backend/trap.hpp"

#include <cassert>
#include <stdexcept>
#include <string>

using namespace backend;

namespace {

ExecResult execute(ExecContext &ctx, const StepRequest &req) {
  if (req.fetch_fault == MMUFault::PAGE)
    return exec_fault(EXC_INST_PAGE, req.fault_addr.value_or(req.pc));
  if (req.fetch_fault == MMUFault::ACCESS)
    return exec_fault(EXC_INST_ACCESS, req.fault_addr.value_or(req.pc));
  if (req.pc & 1)
    return exec_fault(EXC_INST_MISALIGNED, req.pc);

  ctx.len = (req.inst & 3) == 3 ? 4 : 2;
  ctx.inst = ctx.len == 2 ? req.inst & 0xffff : req.inst;
  auto exec = decode(ctx.inst);
  return exec ? exec(ctx) : exec_fault(EXC_ILLEGAL, ctx.inst);
}

} // namespace

SoftBackend::SoftBackend(HartPort port, uint64_t reset_pc) : port(port) {
  reset(reset_pc);
}

void SoftBackend::reset(uint64_t reset_pc) {
  hart = {};
  port.clear_access();
  hart.pc = reset_pc;
  csr_init(hart);
}

bool SoftBackend::tick_wfi() {
  assert(hart.sleeping());
  hart.inputs = port.tick();
  if (hart.pending_irqs())
    hart.wfi = WfiState::WOKEN;
  return hart.sleeping();
}

StepResult SoftBackend::step(const StepRequest &req) {
  if (req.pc != hart.pc)
    throw std::invalid_argument("SoftBackend: expected PC " +
                                std::to_string(hart.pc) + ", got " +
                                std::to_string(req.pc));

  StepResult feedback{};
  if (hart.wfi == WfiState::RUNNING) {
    hart.inputs = port.tick();
  } else {
    // Standalone callers may step while asleep. RTL ticks WFI separately.
    if (hart.sleeping() && tick_wfi()) {
      feedback.event = StepEvent::WAITING;
      feedback.next_pc = hart.pc;
      feedback.sleeping = true;
      return feedback;
    }
    hart.wfi = WfiState::RUNNING;
  }

  if (auto interrupt = pending_interrupt(hart)) {
    hart.pc = raise_trap(hart, interrupt, 0);
    feedback.event = StepEvent::INTERRUPT;
    feedback.next_pc = hart.pc;
    feedback.flush = true;
    feedback.refresh_mmu = true;
    return feedback;
  }

  uint64_t inhibit = hart.csr.mcountinhibit;
  uint64_t old_status = hart.csr.mstatus;
  uint64_t old_fcsr = hart.csr.fcsr();
  hart.gpr.written.reset();
  hart.fpr.written.reset();
  ExecContext ctx{hart, port};
  auto result = execute(ctx, req);

  if (result.fault) {
    hart.pc = raise_trap(hart, result.cause, result.tval);
  } else {
    hart.pc = result.taken ? result.target : req.pc + ctx.len;
    update_counters(hart, inhibit, result);
    feedback.gpr_write = hart.gpr.written;
    feedback.fpr_write = hart.fpr.written;
    feedback.csr_write = result.csr_write;
    feedback.status_changed = hart.csr.mstatus != old_status;
    feedback.fcsr_changed = hart.csr.fcsr() != old_fcsr;
  }

  feedback.next_pc = hart.pc;
  feedback.branch_target = result.target;
  feedback.taken = result.taken;
  feedback.event = result.fault ? StepEvent::EXCEPTION : StepEvent::RETIRED;
  feedback.sleeping = hart.sleeping();
  feedback.flush = result.fault || result.flush || result.fencei;
  // Privilege, satp and PMP changes already refetch. Status writes (including
  // sstatus and FP dirty state) can change the snapshot without a refetch.
  feedback.refresh_mmu =
      result.fault || result.flush || feedback.status_changed;
  feedback.fencei = result.fencei;
  feedback.mmio = result.mmio;
  return feedback;
}

MMUControl HartState::mmu_control() const {
  MMUControl control{
      static_cast<PrivilegeMode>(priv), csr.status(), csr.satp, {}, {}};
  for (unsigned i = 0; i < control.pmpcfg.size(); ++i)
    control.pmpcfg[i] = csr.pmp.read_cfg(i);
  for (unsigned i = 0; i < control.pmpaddr.size(); ++i)
    control.pmpaddr[i] = csr.pmp.read_addr(i);
  return control;
}

MMUContext HartState::mmu_context() const {
  return {static_cast<PrivilegeMode>(priv),
          static_cast<PrivilegeMode>((csr.mstatus & MSTATUS_MPP) >> 11),
          bool(csr.mstatus & MSTATUS_MPRV),
          bool(csr.mstatus & MSTATUS_SUM),
          bool(csr.mstatus & MSTATUS_MXR),
          SATP(csr.satp),
          csr.pmp};
}

uint64_t SoftBackend::csr(uint16_t addr) const {
  auto *desc = backend::csr::lookup(addr);
  if (!desc)
    throw std::invalid_argument("SoftBackend: unknown CSR " +
                                std::to_string(addr));
  return desc->read_value(hart);
}

IsaState SoftBackend::isa_state() const {
  IsaState state{};
  for (unsigned i = 0; i < 32; ++i) {
    state.gpr[i] = hart.gpr.read(i);
    state.fpr[i] = hart.fpr.read(i);
  }
  state.pc = hart.pc;
  state.priv = hart.priv;
  state.wfi_sleep = hart.sleeping();
  snapshot_csrs(hart, state);
  return state;
}
