/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/csr/csr.hpp"
#include "model/backend/exec.hpp"

namespace backend::csr {

constexpr uint64_t ALL = UINT64_MAX;

// A set/clear instruction selects only the bits named by rs1 or zimm.
struct CsrWrite {
  uint64_t value;
  uint64_t mask;
  ExecResult &effects;

  uint64_t apply(uint64_t old) const { return (old & ~mask) | (value & mask); }
};

struct CsrDesc;
using Read = uint64_t (*)(const HartState &, const CsrDesc &);
using Write = void (*)(HartState &, const CsrDesc &, CsrWrite);
using Check = bool (*)(const HartState &, const CsrDesc &);

struct CsrDesc {
  unsigned addr;
  uint64_t Csr::*field = nullptr;
  uint64_t read_mask = ALL;
  uint64_t write_mask = ALL;
  Read read = nullptr;
  Write write = nullptr;
  Check check = nullptr;
  uint64_t reset_value = 0;

  uint64_t read_value(const HartState &hart) const {
    uint64_t value = 0;
    if (read)
      value = read(hart, *this);
    else if (field)
      value = hart.csr.*field;
    return value & read_mask;
  }

  void write_value(HartState &hart, CsrWrite update) const {
    update.mask &= write_mask;
    if (write)
      write(hart, *this, update);
    else if (field)
      hart.csr.*field = update.apply(hart.csr.*field);
  }
};

const CsrDesc *lookup(unsigned addr);

} // namespace backend::csr
