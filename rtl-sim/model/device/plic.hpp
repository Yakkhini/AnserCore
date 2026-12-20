/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

// Interrupt IDs 1..31, with one context each for M-mode and S-mode.
class SoftPLIC {
public:
  bool read(uint64_t offset, unsigned bytes, uint64_t &data);
  bool write(uint64_t offset, unsigned bytes, uint64_t data);

  // Call once per asserted source before each tick. Requests from the
  // same source are ignored until the previous interrupt is completed.
  void set_source(unsigned source);
  // Advance one device clock. IRQ outputs remain stable until the next tick.
  void tick();
  bool irq_pending(unsigned context) const;

private:
  static constexpr unsigned SOURCE_COUNT = 32;
  static constexpr unsigned CONTEXT_COUNT = 2;

  enum class Reg {
    PRIORITY,
    PENDING,
    ENABLE,
    THRESHOLD,
    CLAIM_COMPLETE,
    INVALID
  };
  struct Address {
    Reg reg;
    unsigned index = 0; // Source ID for priority, context ID otherwise.
  };
  static Address decode(uint64_t offset, unsigned bytes);
  unsigned select(unsigned context) const;

  uint32_t priority[SOURCE_COUNT]{};
  uint32_t enable[CONTEXT_COUNT]{};
  uint32_t threshold[CONTEXT_COUNT]{};
  bool irq[CONTEXT_COUNT]{};
  uint32_t pending = 0;
  uint32_t busy = 0; // Accepted by the gateway, awaiting completion.
};
