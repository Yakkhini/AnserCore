/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <atomic>
#include <cstdio>
#include <stdexcept>
#include <type_traits>

using DpiLong = unsigned long long; // SystemVerilog longint unsigned

class MemoryService;
struct Models;

// Bind callbacks before platform reset and keep them bound through teardown.
class DPIContext {
public:
  MemoryService &memory;
  Models &models;

  DPIContext(MemoryService &memory, Models &models)
      : memory(memory), models(models) {
    if (active)
      throw std::logic_error("a DPI context is already bound");
    active = this;
  }
  ~DPIContext() { active = nullptr; }
  DPIContext(const DPIContext &) = delete;
  DPIContext &operator=(const DPIContext &) = delete;

  bool failed() const { return error.load(); }

  // Never propagate a C++ exception across the DPI boundary. Return zeroed
  // outputs until Session regains control and stops the simulation.
  template <typename Callback>
  static auto invoke(const char *name, Callback callback) noexcept {
    using Result = std::invoke_result_t<Callback, DPIContext &>;
    if (!active) {
      std::fprintf(stderr, "%s: no active DPI context\n", name);
      return Result();
    }
    if (active->failed())
      return Result();
    try {
      return callback(*active);
    } catch (const std::exception &e) {
      active->fail(name, e.what());
    } catch (...) {
      active->fail(name, "unknown exception");
    }
    return Result();
  }

private:
  void fail(const char *name, const char *reason) noexcept {
    if (!error.exchange(true))
      std::fprintf(stderr, "%s: %s\n", name, reason);
  }

  inline static DPIContext *active = nullptr;
  std::atomic<bool> error{false};
};
