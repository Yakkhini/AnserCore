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
#include "model/device/clint.hpp"
#include "model/device/plic.hpp"

#include <stdexcept>
#include <string>

using namespace backend;

namespace {

MMUContext make_mmu_context(PrivilegeMode privilege, uint64_t mstatus,
                            uint64_t satp, const PMP &pmp) {
  return {privilege,
          static_cast<PrivilegeMode>((mstatus & MSTATUS_MPP) >> 11),
          bool(mstatus & MSTATUS_MPRV),
          bool(mstatus & MSTATUS_SUM),
          bool(mstatus & MSTATUS_MXR),
          SATP(satp),
          pmp};
}

HartInputs sample_inputs(const SoftCLINT &clint, const SoftPLIC &plic) {
  constexpr unsigned MACHINE_CONTEXT = 0;
  constexpr unsigned SUPERVISOR_CONTEXT = 1;
  uint64_t device_mip = (uint64_t{clint.software_pending()} << MSI) |
                        (uint64_t{clint.timer_pending()} << MTI) |
                        (uint64_t{plic.irq_pending(MACHINE_CONTEXT)} << MEI) |
                        (uint64_t{plic.irq_pending(SUPERVISOR_CONTEXT)} << SEI);
  return {clint.time(), device_mip};
}

ExecResult execute(ExecContext &ctx, const StepRequest &req) {
  if (req.fetch_fault == MMUFault::PAGE)
    return exec_fault(EXC_INST_PAGE, req.fault_addr);
  if (req.fetch_fault == MMUFault::ACCESS)
    return exec_fault(EXC_INST_ACCESS, req.fault_addr);
  if (req.pc & 1)
    return exec_fault(EXC_INST_MISALIGNED, req.pc);

  ctx.len = (req.inst & 3) == 3 ? 4 : 2;
  ctx.inst = ctx.len == 2 ? req.inst & 0xffff : req.inst;
  auto exec = decode(ctx.inst);
  return exec ? exec(ctx) : exec_fault(EXC_ILLEGAL, ctx.inst);
}

} // namespace

SoftBackend::SoftBackend(MemoryService &memory, const SoftMMU &mmu,
                         SoftCLINT &clint, SoftPLIC &plic, SoftUART &uart)
    : mem(memory, mmu, clint, plic, uart), clint(clint), plic(plic) {
  reset(PMAParams::RAM_BASE);
}

void SoftBackend::reset(uint64_t reset_pc) {
  hart = {};
  hart.pc = reset_pc;
  csr_init(hart);
}

StepResult SoftBackend::step(const StepRequest &req) {
  if (req.pc != hart.pc)
    throw std::invalid_argument("SoftBackend: expected PC " +
                                std::to_string(hart.pc) + ", got " +
                                std::to_string(req.pc));

  hart.inputs = sample_inputs(clint, plic);
  uint64_t old_satp = hart.csr.satp;
  uint64_t inhibit = hart.csr.mcountinhibit;
  ExecContext ctx{hart, mem};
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

  StepResult feedback{};
  feedback.next_pc = hart.pc;
  feedback.branch_target = result.target;
  feedback.taken = result.taken;
  feedback.retired = !result.fault;
  feedback.flush = result.fault || interrupt || result.flush || result.fencei ||
                   old_satp != hart.csr.satp;
  feedback.fencei = result.fencei;
  feedback.mmio = result.mmio;
  return feedback;
}

MMUControl HartState::mmu_control() const {
  MMUControl control{
      static_cast<PrivilegeMode>(priv), csr.status(), csr.satp, {}, {}};
  for (unsigned i = 0; i < control.pmpcfg.size(); ++i)
    control.pmpcfg[i] = csr.pmp_word(i);
  for (unsigned i = 0; i < control.pmpaddr.size(); ++i)
    control.pmpaddr[i] = csr.pmp.read_addr(i);
  return control;
}

MMUContext HartState::mmu_context() const {
  return make_mmu_context(static_cast<PrivilegeMode>(priv), csr.mstatus,
                          csr.satp, csr.pmp);
}

MMUContext MMUControl::context() const {
  return make_mmu_context(privilege, mstatus, satp,
                          PMP(pmpcfg.data(), pmpaddr.data()));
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
