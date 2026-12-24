/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/data_access.hpp"
#include "model/isa_state.hpp"

#include <memory>

class Memory;

struct DiffInputs {
  uint64_t time;
  uint64_t device_mip; // External levels only, excluding software-pending bits.
};

struct DiffEvent {
  uint64_t pc;
  StepEvent event;
  DataAccess access;
  uint32_t inst = 0; // DUT instruction for diagnostics only.
};

// The reference fetches from its own RAM. Only external inputs and the
// response to a matching MMIO request may come from the DUT.
class Ref {
public:
  explicit Ref(const Memory &memory);
  ~Ref();

  void reset(uint64_t reset_pc);
  DiffEvent step(DiffInputs inputs, const DataAccess &access);
  IsaState get_state() const;

private:
  struct Impl;
  std::unique_ptr<Impl> impl;
};
