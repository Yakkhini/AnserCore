/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/hart.hpp"
#include "model/backend/port.hpp"
#include "model/backend/types.hpp"

// One hart. A cycle may complete without an instruction.
class SoftBackend {
public:
  SoftBackend(backend::HartPort port, uint64_t reset_pc);

  // Call only for an accepted request while !sleeping().
  StepResult step(const StepRequest &req);

  // Tick once at the end of every non-reset cycle, including stalls and WFI.
  void tick();
  bool sleeping() const { return hart.wfi == backend::WfiState::SLEEPING; }

  // The inputs seen by the last step, before any of its MMIO side effects.
  backend::HartInputs last_inputs() const { return hart.inputs; }
  IsaState isa_state() const;
  MMUControl mmu_control() const { return hart.mmu_control(); }

private:
  backend::HartState hart;
  backend::HartPort port;
};
