/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/csr/csr.hpp"

#include "model/backend/csr/counters/counters.hpp"
#include "model/backend/csr/internal.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"

namespace backend {

// This functional model counts one cycle per retired instruction. Explicit CSR
// writes take precedence over increments, including writes of the same value.
void update_counters(HartState &hart, uint64_t inhibit,
                     const ExecResult &result) {
  if (!(inhibit & csr::CYCLE_BIT) && result.csr_write != CSR_MCYCLE)
    ++hart.csr.mcycle;
  if (!(inhibit & csr::INSTRET_BIT) && result.csr_write != CSR_MINSTRET)
    ++hart.csr.minstret;
}

uint64_t Csr::status() const {
  bool dirty = (mstatus & MSTATUS_FS) == MSTATUS_FS_DIRTY;
  return (mstatus & ~MSTATUS_SD) | (dirty ? MSTATUS_SD : 0);
}

std::optional<uint64_t> csr_access(HartState &hart, unsigned addr, CsrOp op,
                                   uint64_t src, ExecResult &effects) {
  bool writing = op != CsrOp::READ;
  const auto *desc = csr::lookup(addr);
  if (!desc)
    return std::nullopt;
  // CSR[9:8] encodes the minimum privilege; CSR[11:10] == 3 is read-only.
  unsigned min_priv = (addr >> 8) & 3;
  bool read_only = (addr >> 10) == 3;
  if (hart.priv < min_priv || (writing && read_only))
    return std::nullopt;
  if (desc->check && !desc->check(hart, *desc))
    return std::nullopt;

  uint64_t old = op == CsrOp::WRITE ? 0 : desc->read_value(hart);
  if (writing) {
    uint64_t mask = op == CsrOp::SET || op == CsrOp::CLEAR ? src : csr::ALL;
    desc->write_value(hart, {op == CsrOp::CLEAR ? 0 : src, mask, effects});
    effects.csr_write = addr;
  }
  return old;
}

} // namespace backend
