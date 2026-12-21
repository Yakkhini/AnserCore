/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/hart.hpp"
#include "model/backend/instr/operands.hpp"

namespace backend {

class MemoryAccess;

// What one instruction did. step() applies it: a fault becomes the trap,
// taken selects target as the next pc, and mmio means a device was touched.
struct ExecResult {
  bool fault = false;
  uint64_t cause = 0;
  uint64_t tval = 0;
  bool taken = false;
  uint64_t target = 0;
  bool mmio = false;
  bool fencei = false;
  bool flush = false;
  bool wrote_cycle = false;
  bool wrote_instret = false;
};

inline ExecResult exec_fault(uint64_t cause, uint64_t tval) {
  ExecResult result;
  result.fault = true;
  result.cause = cause;
  result.tval = tval;
  return result;
}

inline ExecResult exec_branch(bool taken, uint64_t target) {
  ExecResult result;
  result.taken = taken;
  result.target = target;
  return result;
}

// Inputs for one instruction. inst is the original encoding. len is 2 or 4.
struct ExecContext {
  HartState &hart;
  MemoryAccess &mem;
  uint32_t inst = 0;
  unsigned len = 0;

  uint64_t read(uint8_t rs) const { return hart.gpr.read(rs); }
  ExecResult write_rd(uint8_t rd, uint64_t value) {
    hart.gpr.write(rd, value);
    return {};
  }
};

} // namespace backend
