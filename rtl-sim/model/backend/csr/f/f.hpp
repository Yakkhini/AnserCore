/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/internal.hpp"
#include "model/backend/encoding.hpp"

namespace backend::csr {

inline bool fp_enabled(const HartState &hart, const CsrDesc &) {
  return (hart.csr.mstatus & MSTATUS_FS) != 0;
}

inline void write_fp_field(HartState &hart, const CsrDesc &csr,
                           CsrWrite update) {
  auto &field = hart.csr.*csr.field;
  field = update.apply(field);
  hart.csr.mstatus |= MSTATUS_FS_DIRTY;
}

inline uint64_t read_fcsr(const HartState &hart, const CsrDesc &) {
  return hart.csr.fcsr();
}

inline void write_fcsr(HartState &hart, const CsrDesc &, CsrWrite update) {
  uint64_t value = update.apply(hart.csr.fcsr());
  hart.csr.fflags = value & FLAGS_MASK;
  hart.csr.frm = (value >> ROUNDING_SHIFT) & ROUNDING_MASK;
  hart.csr.mstatus |= MSTATUS_FS_DIRTY;
}

} // namespace backend::csr
