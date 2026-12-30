/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <atomic>
#include <cstdio>
#include <exception>
#include <new>
#include <stdexcept>
#include <system_error>
#include <type_traits>

using DpiLong = unsigned long long; // SystemVerilog longint unsigned

struct Models;

// Bind callbacks before platform reset and keep them bound through teardown.
class DPIContext {
public:
  Models &models;

  explicit DPIContext(Models &models) : models(models) {
    if (active)
      throw std::logic_error("a DPI context is already bound");
    active = this;
  }
  ~DPIContext() { active = nullptr; }
  DPIContext(const DPIContext &) = delete;
  DPIContext &operator=(const DPIContext &) = delete;

  bool has_error() const noexcept { return failed.load(); }

  // After an external failure, final blocks must not change the models.
  void disable() noexcept { disabled = true; }

  void rethrow_host_error() const {
    if (host_error)
      std::rethrow_exception(host_error);
  }

  // Never propagate a C++ exception across the DPI boundary. Return zeroed
  // outputs until control returns to the simulation loop.
  template <typename Callback>
  static auto invoke(const char *name, Callback callback) noexcept {
    using Result = std::invoke_result_t<Callback, DPIContext &>;
    if (!active) {
      std::fprintf(stderr, "%s: no active DPI context\n", name);
      return Result();
    }
    if (active->disabled || active->has_error())
      return Result();
    // Model checks are replayable. Host resource errors must instead
    // reach main after the callbacks return.
    try {
      return callback(*active);
    } catch (const std::system_error &) {
      active->defer_host_error();
    } catch (const std::bad_alloc &) {
      active->defer_host_error();
    } catch (const std::exception &e) {
      if (!active->failed.exchange(true))
        std::fprintf(stderr, "%s: %s\n", name, e.what());
    } catch (...) {
      active->defer_host_error();
    }
    return Result();
  }

private:
  // Only the first failing callback reports a diagnostic or saves an exception.
  void defer_host_error() noexcept {
    if (!failed.exchange(true))
      host_error = std::current_exception();
  }

  inline static DPIContext *active = nullptr;
  bool disabled = false;
  std::atomic<bool> failed{false};
  std::exception_ptr host_error;
};
