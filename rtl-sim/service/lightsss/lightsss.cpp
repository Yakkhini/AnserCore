/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/lightsss/lightsss.hpp"

#include <sys/socket.h>
#include <sys/wait.h>
#include <unistd.h>

#include <cerrno>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <ctime>
#include <stdexcept>
#include <system_error>

#include "service/lightsss/config.hpp"
#include "simulation/options.hpp"

namespace {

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

} // namespace

LightSSSService::LightSSSService(const LightSSSConfig &config)
    : slots(config.slots), interval_milliseconds(config.interval * 1000ull) {
  if (slots == 0)
    throw std::invalid_argument("--lightsss-slots must be positive");
  if (config.interval == 0 || config.interval > 24u * 60u * 60u)
    throw std::invalid_argument("--lightsss-interval must be 1..86400 seconds");
}

LightSSSService::~LightSSSService() {
  // Also reap waiting children if the simulation exits via an exception.
  clear_children();
}

bool LightSSSService::checkpoint_due() const {
  return !failure_cycle && now_milliseconds() >= next_checkpoint;
}

CheckpointRole LightSSSService::checkpoint() {
  // A cycle number starts replay; EOF discards the checkpoint.
  int channel[2];
  if (socketpair(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0, channel) < 0)
    throw std::system_error(errno, std::generic_category(),
                            "LightSSS socketpair");
  flush_stdio();
  pid_t pid = fork();
  if (pid < 0) {
    int error = errno;
    close(channel[0]);
    close(channel[1]);
    throw std::system_error(error, std::generic_category(), "LightSSS fork");
  }
  if (pid > 0) {
    close(channel[1]);
    Checkpoint child{pid, channel[0]};
    try {
      children.push_back(child);
    } catch (...) {
      // The service cannot reap a child it failed to record.
      retire(child);
      throw;
    }
    if (children.size() > slots) {
      retire(children.front());
      children.pop_front();
    }
    next_checkpoint = now_milliseconds() + interval_milliseconds;
    return CheckpointRole::PARENT;
  }

  // Only the parent may keep the other checkpoints alive.
  close(channel[0]);
  for (auto &child : children)
    close(child.fd);
  children.clear();
  uint64_t cycle;
  ssize_t bytes;
  do {
    bytes = recv(channel[1], &cycle, sizeof(cycle), 0);
  } while (bytes < 0 && errno == EINTR);
  close(channel[1]);
  if (bytes != sizeof(cycle))
    _exit(bytes == 0 ? 0 : 1);
  failure_cycle = cycle;
  return CheckpointRole::REPLAY;
}

void LightSSSService::retire(Checkpoint child) {
  close(child.fd);
  while (waitpid(child.pid, nullptr, 0) < 0 && errno == EINTR) {
  }
}

void LightSSSService::clear_children() {
  // Release the other snapshots before waiting for the oldest to replay.
  while (!children.empty()) {
    retire(children.back());
    children.pop_back();
  }
}

void LightSSSService::finish(bool error, uint64_t cycle) {
  if (failure_cycle) {
    if (!error)
      std::fprintf(stderr,
                   "LightSSS: replay ended at cycle %" PRIu64
                   " (target %" PRIu64 ") without reporting an error\n",
                   cycle, *failure_cycle);
    return;
  }
  if (error && !children.empty()) {
    auto &oldest = children.front();
    std::printf("LightSSS: replay checkpoint %d through cycle %" PRIu64 "\n",
                oldest.pid, cycle);
    flush_stdio();
    ssize_t bytes;
    do {
      bytes = send(oldest.fd, &cycle, sizeof(cycle), MSG_NOSIGNAL);
    } while (bytes < 0 && errno == EINTR);
    if (bytes < 0)
      std::perror("LightSSS replay");
  }
  clear_children();
}

void LightSSSConfig::register_options(OptionSet &options) {
  options.add("lightsss", &enabled,
              "on error, replay the oldest checkpoint with waveform recording");
  options.add("lightsss-slots", &slots,
              "number of checkpoint processes (default 2)");
  options.add("lightsss-interval", &interval,
              "wall-clock seconds between checkpoints (default 10)");
}
