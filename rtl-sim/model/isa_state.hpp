/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/params.hpp"

#include <array>
#include <cstdint>

// Snapshot of the architecturally visible state used by observers.
struct IsaState {
  uint64_t gpr[32];
  uint64_t fpr[32];
  uint64_t pc;
  bool wfi_sleep;
  uint64_t mcycle;
  uint64_t priv;
  uint64_t minstret;
  uint64_t mcounteren;
  uint64_t scounteren;
  uint64_t mcountinhibit;
  uint64_t menvcfg;
  uint64_t senvcfg;
  uint64_t mstatus;
  uint64_t sstatus;
  uint64_t mepc;
  uint64_t sepc;
  uint64_t mtval;
  uint64_t stval;
  uint64_t mtvec;
  uint64_t stvec;
  uint64_t mcause;
  uint64_t scause;
  uint64_t satp;
  uint64_t mip;
  uint64_t mie;
  uint64_t mscratch;
  uint64_t sscratch;
  uint64_t mideleg;
  uint64_t medeleg;
  uint64_t fcsr;
  std::array<uint64_t, MMUParams::PMP_ENTRIES / 8> pmpcfg;
  std::array<uint64_t, MMUParams::PMP_ENTRIES> pmpaddr;
};
