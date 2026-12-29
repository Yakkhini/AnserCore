/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <atomic>
#include <exception>

// A stop takes effect at a cycle boundary. A failure can still override it
// during the same tick or while running RTL final blocks.
class SimState {
public:
  bool running() const noexcept { return status.load() == Status::RUNNING; }
  bool failed() const noexcept { return status.load() == Status::FAILED; }

  void request_stop() noexcept {
    auto expected = Status::RUNNING;
    status.compare_exchange_strong(expected, Status::FINISHED);
  }

  // Only the first reporter should print a diagnostic.
  bool fail() noexcept {
    return status.exchange(Status::FAILED) != Status::FAILED;
  }

  // A host exception cannot unwind through RTL. The first failing callback
  // saves it for the simulation thread, after all callbacks have returned.
  void defer_error() noexcept {
    if (fail())
      error = std::current_exception();
  }

  void rethrow_error() const {
    if (error)
      std::rethrow_exception(error);
  }

private:
  enum class Status { RUNNING, FINISHED, FAILED };
  std::atomic<Status> status{Status::RUNNING};
  std::exception_ptr error;
};
