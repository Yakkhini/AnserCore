/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/lightsss/lightsss.hpp"

#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

#include <atomic>
#include <cerrno>
#include <csignal>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <ctime>
#include <new>
#include <stdexcept>
#include <string>
#include <utility>

#include "platform/platform.hpp"
#include "session/options.hpp"

struct LightSSSShare {
  std::atomic<uint32_t> flag;
  std::atomic<int> oldest;
};

namespace {

LightSSSConfig settings;

uint64_t now_milliseconds() {
  timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return static_cast<uint64_t>(now.tv_sec) * 1000ull +
         static_cast<uint64_t>(now.tv_nsec) / 1000000ull;
}

void flush_stdio() {
  std::fflush(stdout);
  std::fflush(stderr);
}

void wait_for_pid(int pid) {
  while (waitpid(pid, nullptr, 0) < 0) {
    if (errno != EINTR) {
      break;
    }
  }
}

} // namespace

LightSSSService::LightSSSService(LightSSSConfig parsed)
    : config_values(std::move(parsed)), is_child(false), has_forked(false),
      interval_milliseconds(0), last_fork_milliseconds(0), share(nullptr) {
  check_config();
  interval_milliseconds =
      static_cast<uint64_t>(config_values.interval) * 1000ull;
  std::setvbuf(stdout, nullptr, _IOLBF, 0);
  flush_stdio();
  void *memory = mmap(nullptr, sizeof(LightSSSShare), PROT_READ | PROT_WRITE,
                      MAP_SHARED | MAP_ANONYMOUS, -1, 0);
  if (memory == MAP_FAILED) {
    throw std::runtime_error("LightSSS mmap failed");
  }
  share = new (memory) LightSSSShare();
  share->flag.store(0);
  share->oldest.store(0);
}

LightSSSService::~LightSSSService() {
  if (share != nullptr) {
    share->~LightSSSShare();
    munmap(share, sizeof(LightSSSShare));
    share = nullptr;
  }
}

void LightSSSService::check_config() {
  if (config_values.slots == 0) {
    throw std::runtime_error("invalid --lightsss-slots " +
                             std::to_string(config_values.slots));
  }
  if (config_values.interval == 0 || config_values.interval > 24u * 60u * 60u) {
    throw std::runtime_error("invalid --lightsss-interval " +
                             std::to_string(config_values.interval));
  }
}

bool LightSSSService::on_rising_edge() {
  if (is_child) {
    return true;
  }
  uint64_t now = now_milliseconds();
  if (has_forked && now - last_fork_milliseconds < interval_milliseconds) {
    return true;
  }
  has_forked = true;
  last_fork_milliseconds = now;
  return spawn();
}

bool LightSSSService::spawn() {
  while (children.size() >= config_values.slots) {
    int oldest = children.back();
    children.pop_back();
    kill(oldest, SIGKILL);
    wait_for_pid(oldest);
  }

  flush_stdio();
  pid_t pid = fork();
  if (pid < 0) {
    std::perror("LightSSS fork");
    return false;
  }
  // Parent process.
  if (pid > 0) {
    children.push_front(pid);
    flush_stdio();
    return true;
  }
  // Child process.
  is_child = true;
  children.clear();
  // Wait until the child is resumed.
  while (share->flag.load(std::memory_order_acquire) == 0) {
    usleep(1000);
  }
  if (share->oldest.load(std::memory_order_relaxed) != getpid()) {
    std::fprintf(stderr, "LightSSS non-oldest child %d woke\n", getpid());
    _exit(1);
  }
  std::printf("LightSSS child %d resumed\n", getpid());
  flush_stdio();
  // Verilator keeps only the forking thread.
  at_clone();
  open_waveform();
  return true;
}

void LightSSSService::wake_up() {
  if (children.empty()) {
    return;
  }
  int oldest = children.back();
  share->oldest.store(oldest, std::memory_order_relaxed);
  for (int pid : children) {
    if (pid == oldest) {
      continue;
    }
    kill(pid, SIGKILL);
    wait_for_pid(pid);
  }
  std::printf("LightSSS wakeup oldest %d\n", oldest);
  flush_stdio();
  share->flag.store(1, std::memory_order_release);
  wait_for_pid(oldest);
  children.clear();
}

void LightSSSService::clear_children() {
  while (!children.empty()) {
    int pid = children.back();
    children.pop_back();
    kill(pid, SIGKILL);
    wait_for_pid(pid);
  }
}

void LightSSSService::finish(bool error) {
  if (is_child) {
    return;
  }
  if (error) {
    wake_up();
    return;
  }
  clear_children();
}

void register_lightsss_options(OptionSet &options) {
  options.add("lightsss", &settings.enabled, "enable LightSSS checkpoints");
  options.add("lightsss-slots", &settings.slots,
              "number of checkpoint processes (default 2)");
  options.add("lightsss-interval", &settings.interval,
              "seconds between checkpoints (default 10)");
}

std::unique_ptr<SimService> create_lightsss() {
  if (!settings.enabled) {
    return nullptr;
  }
  return std::make_unique<LightSSSService>(settings);
}

bool is_lightsss_enabled() { return settings.enabled; }
