/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

class MemoryService;
class SoftMMU;
class SoftCLINT;
class SoftPLIC;
class SoftUART;

namespace backend {

struct HartState;
struct ExecResult;

// Data port of the software backend. Translation uses the executing hart's
// current privilege and CSRs. Devices and RAM are shared with the rest of the
// SoC.
class MemoryAccess {
public:
  MemoryAccess(MemoryService &memory, const SoftMMU &mmu, SoftCLINT &clint,
               SoftPLIC &plic, SoftUART &uart)
      : memory(memory), mmu(mmu), clint(clint), plic(plic), uart(uart) {}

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

  MemoryService &memory;
  const SoftMMU &mmu;
  SoftCLINT &clint;
  SoftPLIC &plic;
  SoftUART &uart;
};

} // namespace backend
