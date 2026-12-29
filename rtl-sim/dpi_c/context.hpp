/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "session/state.hpp"

#include <cstdio>
#include <new>
#include <stdexcept>
#include <system_error>
#include <type_traits>

using DpiLong = unsigned long long; // SystemVerilog longint unsigned

class MemoryService;
struct Models;

// Bind callbacks before platform reset and keep them bound through teardown.
class DPIContext {
public:
  MemoryService &memory;
  Models &models;
  SimState &state;

  DPIContext(MemoryService &memory, Models &models, SimState &state)
      : memory(memory), models(models), state(state) {
    if (active)
      throw std::logic_error("a DPI context is already bound");
    active = this;
  }
  ~DPIContext() { active = nullptr; }
  DPIContext(const DPIContext &) = delete;
  DPIContext &operator=(const DPIContext &) = delete;

  // Never propagate a C++ exception across the DPI boundary. Return zeroed
  // outputs until Session regains control and stops the simulation.
  template <typename Callback>
  static auto invoke(const char *name, Callback callback) noexcept {
    using Result = std::invoke_result_t<Callback, DPIContext &>;
    if (!active) {
      std::fprintf(stderr, "%s: no active DPI context\n", name);
      return Result();
    }
    if (active->state.failed())
      return Result();
    // Model checks are replayable. Host resource errors must instead
    // reach main after the callbacks return.
    try {
      return callback(*active);
    } catch (const std::system_error &) {
      active->state.defer_error();
    } catch (const std::bad_alloc &) {
      active->state.defer_error();
    } catch (const std::exception &e) {
      if (active->state.fail())
        std::fprintf(stderr, "%s: %s\n", name, e.what());
    } catch (...) {
      active->state.defer_error();
    }
    return Result();
  }

private:
  inline static DPIContext *active = nullptr;
};
