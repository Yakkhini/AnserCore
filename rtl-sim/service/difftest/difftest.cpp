/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/difftest.hpp"

#include "service/difftest/comparator.hpp"

#include <algorithm>
#include <stdexcept>
#include <string>

using namespace difftest;

std::size_t StoreEvent::split_write(uint64_t pa, std::size_t bytes,
                                    uint64_t value,
                                    std::array<StoreEvent, 2> &beats) noexcept {
  if (!bytes || bytes > sizeof(value))
    return 0;
  std::size_t count = 0;
  while (bytes) {
    unsigned offset = pa & 7;
    unsigned lane_bytes = std::min<std::size_t>(bytes, 8 - offset);
    uint8_t mask = static_cast<uint8_t>(((1u << lane_bytes) - 1) << offset);
    beats[count++] = {pa - offset, value << (8 * offset), mask};
    pa += lane_bytes;
    bytes -= lane_bytes;
    value = lane_bytes == 8 ? 0 : value >> (8 * lane_bytes);
  }
  return count;
}

void DiffTest::reset(uint64_t reset_pc, const ArchState &initial) {
  ready = false;
  ref.reset(reset_pc);
  steps = 0;
  port = {};
  dut_stores.clear();
  ref_stores.clear();
  Comparator{0, reset_pc}.compare_state(initial, ref.get_state());
  ready = true;
}

void DiffTest::on_store(const StoreEvent &store) {
  if (!store.mask || (store.addr & 7))
    throw std::invalid_argument("DiffTest: invalid DUT store beat");
  dut_stores.push_back(store);
  match_stores();
}

void DiffTest::match_stores() {
  // Each call adds one store to one side, so at most one pair is ready.
  if (!dut_stores.empty() && !ref_stores.empty()) {
    Comparator::compare_store(dut_stores.front(), ref_stores.front());
    dut_stores.pop_front();
    ref_stores.pop_front();
  }
  constexpr std::size_t MAX_PENDING = 1024;
  if (dut_stores.size() > MAX_PENDING || ref_stores.size() > MAX_PENDING)
    throw std::runtime_error("DiffTest: too many unmatched stores");
}

void DiffTest::on_mmio(const MmioAccess &access) {
  if (port.response || !access.bytes || access.bytes > 8)
    throw std::invalid_argument("DiffTest: duplicate or invalid MMIO response");
  port.response = access;
}

void DiffTest::step_ref() {
  ref.step();
  if (port.error)
    throw std::runtime_error("DiffTest step " + std::to_string(steps) + ": " +
                             port.error);
  if (port.response && !port.used_mmio)
    throw std::runtime_error("DiffTest: unconsumed MMIO response");
  for (std::size_t i = 0; i < port.store_count; ++i) {
    if (!port.stores[i].mask)
      throw std::runtime_error("DiffTest: invalid REF store beat");
    ref_stores.push_back(port.stores[i]);
    match_stores();
  }
  port = {};
}

void DiffTest::check(const InstrCommit *commits, std::size_t width,
                     const ArchEvent &event, const ArchState &after) {
  if (!ready)
    throw std::logic_error("DiffTest: check before reset");
  // Ignore trailing bubbles before testing whether a boundary is exclusive.
  while (width && !commits[width - 1].valid)
    --width;
  if (!width && !event.valid) {
    if (port.response)
      throw std::invalid_argument("DiffTest: MMIO without retirement or trap");
    return;
  }

  Comparator compare{};
  if (event.valid) {
    if (width)
      throw std::invalid_argument("DiffTest: retirement and trap overlap");
    compare = {++steps, event.exception_pc};
    compare.compare_pc(ref.pc());
    step_ref();
  } else {
    for (std::size_t i = 0; i < width; ++i) {
      const auto &commit = commits[i];
      if (!commit.valid)
        continue;
      if (port.response && i + 1 != width)
        throw std::invalid_argument("DiffTest: MMIO must retire alone");
      compare = {++steps, commit.pc, commit.instr, i};
      compare.compare_pc(ref.pc());
      step_ref();
    }
  }

  auto state = ref.get_state();
  if (event.valid)
    compare.compare_trap(event, state);
  compare.compare_state(after, state);
}

void DiffTest::finish() const {
  if (port.response)
    throw std::runtime_error("DiffTest: pending MMIO response at finish");
  if (!dut_stores.empty() || !ref_stores.empty())
    throw std::runtime_error("DiffTest: unmatched stores at finish: DUT=" +
                             std::to_string(dut_stores.size()) +
                             " REF=" + std::to_string(ref_stores.size()));
}
