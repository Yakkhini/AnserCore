/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/backend.hpp"

#include "model/backend/csr/csr.hpp"
#include "model/backend/decode.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"
#include "model/backend/trap.hpp"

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
  hart.pc = reset_pc;
  csr_init(hart);
}

void SoftBackend::tick() {
  port.tick_devices();
  if (sleeping() && (port.inputs().device_mip & hart.csr.mie))
    hart.wfi = WfiState::WOKEN;
}

StepResult SoftBackend::step(const StepRequest &req) {
  if (req.pc != hart.pc)
    throw std::invalid_argument("SoftBackend: expected PC " +
                                std::to_string(hart.pc) + ", got " +
                                std::to_string(req.pc));

  StepResult feedback{};
  if (sleeping()) {
    feedback.next_pc = hart.pc;
    return feedback;
  }

  hart.inputs = port.inputs();
  if (hart.wfi == WfiState::WOKEN) {
    hart.wfi = WfiState::RUNNING;
    // An eligible interrupt must save the PC after WFI, before executing it.
    if (auto interrupt = pending_interrupt(hart)) {
      hart.pc = raise_trap(hart, interrupt, 0);
      feedback.next_pc = hart.pc;
      feedback.flush = true;
      return feedback;
    }
  }

  uint64_t inhibit = hart.csr.mcountinhibit;
  ExecContext ctx{hart, port};
  auto result = execute(ctx, req);
  update_counters(hart, inhibit, result);

  if (result.fault)
    hart.pc = raise_trap(hart, result.cause, result.tval);
  else
    hart.pc = result.taken ? result.target : req.pc + ctx.len;

  // A pending interrupt sees the new CSR values and saves the next PC.
  uint64_t interrupt = pending_interrupt(hart);
  if (interrupt)
    hart.pc = raise_trap(hart, interrupt, 0);

  feedback.next_pc = hart.pc;
  feedback.branch_target = result.target;
  feedback.taken = result.taken;
  feedback.retired = !result.fault;
  feedback.flush = result.fault || interrupt || result.flush || result.fencei;
  feedback.fencei = result.fencei;
  feedback.mmio = result.mmio;
  return feedback;
}

MMUControl HartState::mmu_control() const {
  return {static_cast<PrivilegeMode>(priv), csr.status(), csr.satp,
          csr.pmp.registers()};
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

IsaState SoftBackend::isa_state() const {
  IsaState state{};
  for (unsigned i = 0; i < 32; ++i) {
    state.gpr[i] = hart.gpr.read(i);
    state.fpr[i] = hart.fpr[i];
  }
  state.pc = hart.pc;
  state.priv = hart.priv;
  snapshot_csrs(hart, state);
  return state;
}
