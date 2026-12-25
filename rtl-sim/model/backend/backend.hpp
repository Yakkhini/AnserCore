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
  const DataAccess &last_access() const { return port.last_access(); }
  IsaState isa_state() const;
  MMUControl mmu_control() const { return hart.mmu_control(); }
  MMUContext mmu_context() const { return hart.mmu_context(); }

private:
  backend::HartState hart;
  backend::HartPort port;
};
