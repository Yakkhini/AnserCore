/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/data_access.hpp"
#include "model/hart_inputs.hpp"

#include <cstdint>

class Memory;
class SoftMMU;
class SoftCLINT;
class SoftPLIC;
class SoftUART;

namespace backend {

struct HartState;
struct ExecResult;

// Connect one hart to the same RAM and devices for data and interrupt inputs.
// The caller owns the models.
class HartPort {
public:
  HartPort(Memory &memory, const SoftMMU &mmu, SoftCLINT &clint, SoftPLIC &plic,
           SoftUART &uart)
      : memory(memory), mmu(mmu), clint(clint), plic(plic), uart(uart) {}

  // Advance the devices, then sample inputs before this step's MMIO accesses.
  HartInputs tick();
  void clear_access() { access = {}; }
  const DataAccess &last_access() const { return access; }
  ExecResult load(const HartState &hart, uint64_t addr, unsigned size,
                  uint64_t &value);
  ExecResult store(HartState &hart, uint64_t addr, unsigned size,
                   uint64_t value);

  // Atomic instructions resolve RAM once, before any read or write.
  ExecResult atomic_address(const HartState &hart, uint64_t addr, unsigned size,
                            bool store, uint64_t &pa) const;
  uint64_t read_ram(uint64_t pa, unsigned size) const;
  void write_ram(uint64_t pa, unsigned size, uint64_t value);

private:
  ExecResult resolve(const HartState &hart, uint64_t addr, unsigned size,
                     bool store, uint64_t &pa) const;
  bool access_device(uint64_t pa, unsigned size, bool store, uint64_t &data);

  Memory &memory;
  const SoftMMU &mmu;
  SoftCLINT &clint;
  SoftPLIC &plic;
  SoftUART &uart;
  DataAccess access;
};

} // namespace backend
