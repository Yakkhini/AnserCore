/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/trace.hpp"

#include <cstddef>
#include <cstdint>
#include <stdexcept>

// One synchronous reference step. Record callback errors here and report them
// only after returning from the reference C library.
class RefPort {
public:
  void begin_step(const DataAccess &access) {
    observed = {};
    reported = false;
    error = nullptr;
    response = access.kind == Kind::MMIO_READ || access.kind == Kind::MMIO_WRITE
                   ? access
                   : DataAccess{};
  }

  void on_event(uint64_t pc, uint64_t next_pc, StepEvent event) {
    if (reported)
      error = "multiple reference events";
    reported = true;
    observed.pc = pc;
    observed.next_pc = next_pc;
    observed.event = event;
  }

  void on_store(uint64_t pa, std::size_t bytes, uint64_t data, bool success) {
    record(Kind::STORE, pa, bytes, data, success);
  }

  bool mmio_read(uint64_t pa, std::size_t bytes, uint64_t &data) {
    bool ok = matches(Kind::MMIO_READ, pa, bytes);
    data = ok ? response.data : 0;
    return record(Kind::MMIO_READ, pa, bytes, data, ok);
  }

  bool mmio_write(uint64_t pa, std::size_t bytes, uint64_t data) {
    return record(Kind::MMIO_WRITE, pa, bytes, data,
                  matches(Kind::MMIO_WRITE, pa, bytes));
  }

  const HartEvent &finish_step() const {
    if (error)
      throw std::runtime_error(error);
    if (!reported)
      throw std::runtime_error("missing reference event");
    return observed;
  }

private:
  using Kind = DataAccess::Kind;

  // Always record the actual request. The comparator checks kind, address and
  // width even for a rejected transfer or an unconsumed response.
  bool matches(Kind kind, uint64_t pa, std::size_t bytes) const {
    return response.kind == kind && response.address == pa &&
           response.bytes == bytes && response.success;
  }

  bool record(Kind kind, uint64_t pa, std::size_t bytes, uint64_t data,
              bool success) {
    if (observed.access.kind != Kind::NONE || !bytes || bytes > sizeof(data)) {
      error = "invalid RV64GC reference memory transfer sequence";
      return false;
    }
    observed.access = {kind, pa, static_cast<unsigned>(bytes), data, success};
    return success;
  }

  HartEvent observed{};
  DataAccess response{};
  bool reported = false;
  const char *error = nullptr;
};
