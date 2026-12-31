/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <verilated.h>

#include <cstdint>
#include <functional>
#include <memory>
#include <stdexcept>
#include <string>

#include "VTop.h"
#include "platform/config.hpp"
#include "platform/platform.hpp"
#include "simulation/options.hpp"

#if defined(EMU_TRACE_FST)
#include <verilated_fst_c.h>
using TraceFile = VerilatedFstC;
#define EMU_HAS_TRACE 1
#elif defined(EMU_TRACE_VCD)
#include <verilated_vcd_c.h>
using TraceFile = VerilatedVcdC;
#define EMU_HAS_TRACE 1
#endif

struct Platform::Impl {
  VerilatedContext context;
  std::unique_ptr<VTop> dut;
#if defined(EMU_HAS_TRACE)
  std::unique_ptr<TraceFile> waveform;
#endif
};

Platform::Platform(const PlatformConfig &config, int argc, char **argv)
    : config(config), impl(std::make_unique<Impl>()) {
  auto &context = impl->context;
  context.commandArgs(argc, argv);
  // Report $stop via gotError() so the simulation can request replay.
  context.fatalOnError(false);
#if defined(EMU_HAS_TRACE)
  // Tracing must be enabled before reset, even if the file opens on replay.
  if (config.dump_wave || config.wave_on_replay) {
    context.traceEverOn(true);
  }
#endif
  impl->dut = std::make_unique<VTop>(&context);
}

Platform::~Platform() = default;

bool Platform::has_finished() const { return impl->context.gotFinish(); }
bool Platform::has_error() const { return impl->context.gotError(); }
void Platform::finish() { impl->dut->final(); }

CheckpointRole
Platform::checkpoint(const std::function<CheckpointRole()> &save) {
  auto &dut = *impl->dut;
  dut.prepareClone();
  CheckpointRole role;
  try {
    role = save();
  } catch (...) {
    dut.atClone();
    throw;
  }
  dut.atClone();
  return role;
}

void Platform::reset() {
  if (config.dump_wave && !config.wave_on_replay)
    open_waveform();

  impl->dut->reset = 1;
  for (uint32_t cycle = 0; cycle < config.reset_cycles; ++cycle) {
    tick();
    if (has_finished() || has_error())
      break;
  }
  impl->dut->reset = 0;
}

void Platform::open_waveform() {
#if defined(EMU_HAS_TRACE)
  auto &waveform = impl->waveform;
  std::string path = config.wave_path;
  if (path.empty()) {
#if defined(EMU_TRACE_FST)
    path = "wave.fst";
#else
    path = "wave.vcd";
#endif
  }
  waveform = std::make_unique<TraceFile>();
  impl->dut->trace(waveform.get(), 99);
  waveform->open(path.c_str());
  if (!waveform->isOpen())
    throw std::runtime_error("cannot open waveform file: " + path);
#endif
}

void Platform::tick() {
  auto &dut = *impl->dut;
  auto &context = impl->context;
  dut.clock = 0;
  dut.eval();
#if defined(EMU_HAS_TRACE)
  if (impl->waveform && config.dump_wave_full) {
    impl->waveform->dump(context.time());
  }
#endif
  context.timeInc(1);

  dut.clock = 1;
  dut.eval();
#if defined(EMU_HAS_TRACE)
  if (impl->waveform) {
    impl->waveform->dump(context.time());
  }
#endif
  context.timeInc(1);
}

void PlatformConfig::register_options(OptionSet &options) {
  options.add("reset-cycles", &reset_cycles,
              "reset for N cycles before the main loop (default 50)");
  options.add("dump-wave", &dump_wave,
              "record from reset unless --lightsss selects replay only");
  options.add("dump-wave-full", &dump_wave_full,
              "record both half-cycles with --dump-wave or --lightsss");
  options.add("wave-path", &wave_path, "waveform output path");
}
