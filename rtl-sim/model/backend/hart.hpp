/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/types.hpp"
#include "model/hart_inputs.hpp"

#include <array>
#include <optional>

namespace backend {

// RV64GC writes at most one destination per register file per instruction.
// Record the destination even if the value does not change.
template <bool HardwiredZero> class RegisterFile {
public:
  uint64_t read(uint8_t rs) const { return values.at(rs); }
  void write(uint8_t rd, uint64_t value) {
    if (HardwiredZero && rd == 0)
      return;
    values[rd] = value;
    written = rd;
  }

  std::optional<uint8_t> written;

private:
  std::array<uint64_t, 32> values{};
};

constexpr unsigned FLAGS_MASK = 0x1f;
constexpr unsigned ROUNDING_SHIFT = 5;
constexpr unsigned ROUNDING_MASK = 7;

// Architectural CSRs and PMP. mip stores the software-writable pending bits.
struct Csr {
  uint64_t fflags;
  uint64_t frm;
  uint64_t fcsr() const { return (frm << ROUNDING_SHIFT) | fflags; }

  uint64_t mstatus;
  uint64_t status() const; // Derive SD from FS for every observer.
  uint64_t medeleg;
  uint64_t mideleg;
  uint64_t mie;
  uint64_t mip;
  uint64_t mtvec;
  uint64_t mscratch;
  uint64_t mepc;
  uint64_t mcause;
  uint64_t mtval;
  uint64_t mcounteren;
  uint64_t menvcfg;
  uint64_t mcountinhibit;
  uint64_t mcycle;
  uint64_t minstret;
  uint64_t stvec;
  uint64_t scounteren;
  uint64_t senvcfg;
  uint64_t sscratch;
  uint64_t sepc;
  uint64_t scause;
  uint64_t stval;
  uint64_t satp;
  PMP pmp;
};

struct Reservation {
  bool valid;
  uint64_t addr;
  uint8_t len;
};

// WOKEN holds a pending interrupt sample until the next frontend slot.
enum class WfiState { RUNNING, SLEEPING, WOKEN };

// Architectural state of one hart.
struct HartState {
  RegisterFile<true> gpr;
  RegisterFile<false> fpr;
  Csr csr{};
  HartInputs inputs{};
  uint64_t mip() const { return csr.mip | inputs.device_mip; }
  uint64_t pending_irqs() const { return mip() & csr.mie; }
  WfiState wfi = WfiState::RUNNING;
  bool sleeping() const { return wfi == WfiState::SLEEPING; }
  uint64_t pc = 0;
  unsigned char priv = 3;
  Reservation lr{};

  MMUControl mmu_control() const;
  MMUContext mmu_context() const;
};

} // namespace backend
