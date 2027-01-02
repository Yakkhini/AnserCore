/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/device/plic.hpp"

#include <cassert>

void SoftPLIC::set_source(unsigned source) {
  assert(source > 0 && source < SOURCE_COUNT);
  uint32_t bit = 1u << source;
  if (busy & bit)
    return;
  busy |= bit;
  pending |= bit;
}

unsigned SoftPLIC::select(unsigned context) const {
  uint32_t candidates = pending & enable[context];
  if (!candidates)
    return 0;
  unsigned best = 0;
  // Ascending order breaks equal priorities in favor of the lower ID.
  for (unsigned id = 1; id < SOURCE_COUNT; ++id)
    if ((candidates & (1u << id)) && priority[id] > priority[best])
      best = id;
  return best;
}

void SoftPLIC::tick() {
  for (unsigned ctx = 0; ctx < CONTEXT_COUNT; ++ctx) {
    unsigned id = select(ctx);
    irq[ctx] = id != 0 && priority[id] > threshold[ctx];
  }
}

bool SoftPLIC::irq_pending(unsigned context) const {
  assert(context < CONTEXT_COUNT);
  return irq[context];
}

SoftPLIC::Address SoftPLIC::decode(uint64_t offset, unsigned bytes) {
  if (bytes != 4 || offset % 4)
    return {Reg::INVALID};
  if (offset < SOURCE_COUNT * 4)
    return {Reg::PRIORITY, static_cast<unsigned>(offset / 4)};
  if (offset == 0x1000)
    return {Reg::PENDING};
  for (unsigned ctx = 0; ctx < CONTEXT_COUNT; ++ctx) {
    if (offset == 0x2000 + ctx * 0x80)
      return {Reg::ENABLE, ctx};
    if (offset == 0x200000 + ctx * 0x1000)
      return {Reg::THRESHOLD, ctx};
    if (offset == 0x200004 + ctx * 0x1000)
      return {Reg::CLAIM_COMPLETE, ctx};
  }
  return {Reg::INVALID};
}

bool SoftPLIC::read(uint64_t offset, unsigned bytes, uint64_t &data) {
  auto [reg, index] = decode(offset, bytes);
  switch (reg) {
  case Reg::PRIORITY:
    data = priority[index];
    break;
  case Reg::PENDING:
    data = pending;
    break;
  case Reg::ENABLE:
    data = enable[index];
    break;
  case Reg::THRESHOLD:
    data = threshold[index];
    break;
  case Reg::CLAIM_COMPLETE:
    // A claim ignores the notification threshold and consumes the request.
    data = select(index);
    pending &= ~(1u << data);
    break;
  case Reg::INVALID:
    return false;
  }
  return true;
}

bool SoftPLIC::write(uint64_t offset, unsigned bytes, uint64_t data) {
  constexpr uint32_t PRIORITY_MASK = 7;
  uint32_t value = static_cast<uint32_t>(data);
  auto [reg, index] = decode(offset, bytes);
  switch (reg) {
  case Reg::PRIORITY:
    if (index != 0)
      priority[index] = value & PRIORITY_MASK;
    break;
  case Reg::PENDING:
    break; // Read-only.
  case Reg::ENABLE:
    enable[index] = value & ~1u;
    break;
  case Reg::THRESHOLD:
    threshold[index] = value & PRIORITY_MASK;
    break;
  case Reg::CLAIM_COMPLETE:
    if (value < SOURCE_COUNT && (enable[index] & (1u << value)))
      busy &= ~(1u << value);
    break;
  case Reg::INVALID:
    return false;
  }
  return true;
}
