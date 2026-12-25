/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/hart_inputs.hpp"
#include "model/isa_state.hpp"

#include <memory>

class Memory;
class RefPort;

// The reference fetches from its own RAM. Only external inputs and the
// response to a matching MMIO request may come from the DUT.
class Ref {
public:
  Ref(const Memory &memory, RefPort &port);
  ~Ref();

  void reset(uint64_t reset_pc);
  void set_inputs(const HartInputs &inputs);
  void step(); // Reports one event through the borrowed port.
  IsaState get_state() const;

private:
  struct Impl;
  std::unique_ptr<Impl> impl;
};
