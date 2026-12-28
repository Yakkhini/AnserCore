/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/hart.hpp"
#include "model/backend/port.hpp"
#include "model/backend/types.hpp"
#include "model/hart_inputs.hpp"

// One hart. Each step samples the devices once, even on a trap or WFI wait.
class SoftBackend {
public:
  SoftBackend(backend::HartPort port, uint64_t reset_pc);

  // Reset only this hart, preserving RAM and device state.
  void reset(uint64_t reset_pc);
  StepResult step(const StepRequest &req);
  // Clock a sleeping hart without a frontend slot. False means the next
  // step can proceed using the wakeup sample, without ticking devices again.
  [[nodiscard]] bool tick_wfi();

  // The inputs seen by the last step, before any of its MMIO side effects.
  HartInputs last_inputs() const { return hart.inputs; }
  const DataAccesses &last_accesses() const { return port.last_accesses(); }
  PrivilegeMode privilege() const {
    return static_cast<PrivilegeMode>(hart.priv);
  }
  uint64_t gpr(uint8_t index) const { return hart.gpr.read(index); }
  uint64_t fpr(uint8_t index) const { return hart.fpr.read(index); }
  // Observe an implemented CSR without performing a guest CSR access.
  uint64_t csr(uint16_t addr) const;
  IsaState isa_state() const;
  MMUControl mmu_control() const { return hart.mmu_control(); }
  // Borrows this hart's PMP. Consume before the next step or reset.
  MMUContext mmu_context() const { return hart.mmu_context(); }

private:
  backend::HartState hart;
  backend::HartPort port;
};
