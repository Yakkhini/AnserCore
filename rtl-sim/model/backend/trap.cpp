/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/trap.hpp"

#include "model/backend/encoding.hpp"
#include "model/backend/hart.hpp"

namespace backend {

uint64_t pending_interrupt(const HartState &hart) {
  uint64_t pending = hart.mip() & hart.csr.mie;
  uint64_t eligible = 0;
  if (hart.priv < 3 || (hart.csr.mstatus & MSTATUS_MIE)) {
    eligible = pending & ~hart.csr.mideleg;
  }
  if (!eligible && (hart.priv == 0 ||
                    (hart.priv == 1 && (hart.csr.mstatus & MSTATUS_SIE)))) {
    eligible = pending & hart.csr.mideleg;
  }
  for (unsigned code : {MEI, MSI, MTI, SEI, SSI, STI}) {
    if (eligible & (1ull << code))
      return INTERRUPT | code;
  }
  return 0;
}

uint64_t raise_trap(HartState &hart, uint64_t cause, uint64_t tval) {
  uint64_t code = cause & ~INTERRUPT;
  uint64_t delegation =
      (cause & INTERRUPT) ? hart.csr.mideleg : hart.csr.medeleg;
  bool to_s = hart.priv <= 1 && code < 64 && ((delegation >> code) & 1ull) != 0;
  uint64_t status = hart.csr.mstatus;
  uint64_t vector = 0;
  if (to_s) {
    hart.csr.sepc = hart.pc & ~1ull;
    hart.csr.scause = cause;
    hart.csr.stval = tval;
    uint64_t spie = (status & MSTATUS_SIE) != 0 ? MSTATUS_SPIE : 0;
    status &= ~(MSTATUS_SPP | MSTATUS_SPIE | MSTATUS_SIE);
    if (hart.priv == 1) {
      status |= MSTATUS_SPP;
    }
    status |= spie;
    hart.priv = 1;
    vector = hart.csr.stvec;
  } else {
    hart.csr.mepc = hart.pc & ~1ull;
    hart.csr.mcause = cause;
    hart.csr.mtval = tval;
    uint64_t pie = (status & MSTATUS_MIE) != 0 ? MSTATUS_MPIE : 0;
    status &= ~(MSTATUS_MPP | MSTATUS_MPIE | MSTATUS_MIE);
    status |= (static_cast<uint64_t>(hart.priv) << 11) | pie;
    hart.priv = 3;
    vector = hart.csr.mtvec;
  }
  hart.csr.mstatus = status;
  bool vectored = (cause & INTERRUPT) && (vector & TVEC_MODE) == VECTORED;
  return (vector & ~TVEC_MODE) + (vectored ? 4 * code : 0);
}

} // namespace backend
