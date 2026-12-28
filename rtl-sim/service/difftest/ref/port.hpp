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
#include <sstream>
#include <stdexcept>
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
    request.reset();
    error = nullptr;
  }

  // Borrowed until the next begin_step().
  const Observation &finish_step(uint64_t step, uint64_t pc) const {
    auto fail = [&](const char *message) {
      std::ostringstream out;
      out << "DiffTest step " << step << " pc=0x" << std::hex << pc << ": "
          << message;
      if (response)
        describe(out, "DUT", *response);
      if (request)
        describe(out, "REF", *request);
      throw std::runtime_error(out.str());
    };
    if (error)
      fail(error);
    if (!reported)
      fail("missing reference event");
    if (response && !request)
      fail("unconsumed MMIO response");
    return observed;
  }

  void on_retire() { report({}); }
  void on_trap(uint64_t epc, uint64_t cause) {
    report(difftest::Trap{epc, cause});
  }

  void on_store(uint64_t pa, std::size_t bytes, uint64_t data) noexcept {
    if (request || !bytes || bytes > sizeof(data)) {
      error = "invalid reference store";
      return;
    }
    try {
      observed.stores.push_back({pa, bytes, data});
    } catch (...) {
      error = "cannot record reference store";
    }
  }

  bool mmio_read(uint64_t pa, std::size_t bytes, uint64_t &data) noexcept {
    if (!match(Mmio::Kind::READ, pa, bytes))
      return false;
    data = response->data;
    return response->success;
  }

  bool mmio_write(uint64_t pa, std::size_t bytes, uint64_t data) noexcept {
    if (!match(Mmio::Kind::WRITE, pa, bytes, data))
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
  std::optional<Mmio> request;
  bool reported = false;
  const char *error = nullptr;

  void report(std::optional<difftest::Trap> trap) {
    if (reported)
      error = "duplicate reference event";
    reported = true;
    observed.trap = trap;
  }

  static void describe(std::ostream &out, const char *side,
                       const Mmio &access) {
    bool write = access.kind == Mmio::Kind::WRITE;
    out << " " << side << "=" << (write ? "write " : "read ") << std::dec
        << access.bytes << "B@0x" << std::hex << access.addr;
    if (write)
      out << " data=0x" << access.data;
  }

  bool match(Mmio::Kind kind, uint64_t pa, std::size_t bytes,
             uint64_t data = 0) noexcept {
    if (error)
      return false;
    if (request || !observed.stores.empty() || !response)
      error = "unexpected reference MMIO request";
    else if (response->kind != kind)
      error = "MMIO direction mismatch";
    else if (response->addr != pa)
      error = "MMIO address mismatch";
    else if (!bytes || bytes > 8 || response->bytes != bytes)
      error = "MMIO width mismatch";
    request = Mmio{kind, pa, bytes, data, false};
    return !error;
  }
};
