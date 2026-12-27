/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/types.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

// One independently observed REF event. The C callbacks record protocol
// failures here; only finish_step() may throw, after the adapter returns.
class RefPort {
public:
  using Mmio = difftest::MmioAccess;

  struct Observation {
    std::optional<difftest::Trap> trap;
    std::vector<difftest::MemoryWrite> stores;
  };

  void begin_step(std::optional<Mmio> mmio = {}) {
    response = mmio;
    observed.stores.clear();
    observed.trap = {};
    reported = false;
    used_mmio = false;
    error = nullptr;
  }

  // Borrowed until the next begin_step().
  const Observation &finish_step(uint64_t step) const {
    auto fail = [step](const char *message) {
      throw std::runtime_error("DiffTest step " + std::to_string(step) + ": " +
                               message);
    };
    if (error)
      fail(error);
    if (!reported)
      fail("missing reference event");
    if (response && !used_mmio)
      fail("unconsumed MMIO response");
    return observed;
  }

  void on_retire() { report({}); }
  void on_trap(uint64_t epc, uint64_t cause) {
    report(difftest::Trap{epc, cause});
  }

  void on_store(uint64_t pa, std::size_t bytes, uint64_t data) noexcept {
    if (used_mmio || !bytes || bytes > sizeof(data)) {
      error = "invalid reference store";
      return;
    }
    try {
      observed.stores.push_back({pa, bytes, data});
    } catch (...) {
      error = "cannot record reference store";
    }
  }

  bool mmio_read(uint64_t pa, std::size_t bytes, uint64_t &data) {
    if (!match(Mmio::Kind::READ, pa, bytes))
      return false;
    data = response->data;
    return response->success;
  }

  bool mmio_write(uint64_t pa, std::size_t bytes, uint64_t data) {
    if (!match(Mmio::Kind::WRITE, pa, bytes))
      return false;
    // Bits above the transfer width are not part of the write.
    uint64_t mask = bytes == 8 ? UINT64_MAX : (uint64_t{1} << (8 * bytes)) - 1;
    if ((data & mask) != (response->data & mask)) {
      error = "MMIO write data mismatch";
      return false;
    }
    return response->success;
  }

private:
  Observation observed;
  std::optional<Mmio> response;
  bool reported = false;
  bool used_mmio = false;
  const char *error = nullptr;

  void report(std::optional<difftest::Trap> trap) {
    if (reported)
      error = "duplicate reference event";
    reported = true;
    observed.trap = trap;
  }

  bool match(Mmio::Kind kind, uint64_t pa, std::size_t bytes) {
    if (used_mmio || !observed.stores.empty() || !response)
      error = "unexpected reference MMIO request";
    else if (response->kind != kind)
      error = "MMIO direction mismatch";
    else if (response->addr != pa)
      error = "MMIO address mismatch";
    else if (!bytes || bytes > 8 || response->bytes != bytes)
      error = "MMIO width mismatch";
    if (error)
      return false;
    used_mmio = true;
    return true;
  }
};
