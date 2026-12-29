/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <verilated.h>

#include <cstdint>
#include <memory>
#include <stdexcept>
#include <string>

#include "VTop.h"
#include "platform/platform.hpp"
#include "session/options.hpp"

#if defined(EMU_TRACE_FST)
#include <verilated_fst_c.h>
using TraceFile = VerilatedFstC;
#define EMU_HAS_TRACE 1
#elif defined(EMU_TRACE_VCD)
#include <verilated_vcd_c.h>
using TraceFile = VerilatedVcdC;
#define EMU_HAS_TRACE 1
#endif

namespace {

class VerilatorPlatform final : public Platform {
public:
  VerilatorPlatform(const PlatformConfig &config, int argc, char **argv);

  void reset() override;
  void tick() override;
  bool has_finished() override { return context->gotFinish(); }
  bool has_error() override { return context->gotError(); }
  void finish() override { dut->final(); }
  void open_waveform() override;
  void prepare_clone() override { dut->prepareClone(); }
  void at_clone() override { dut->atClone(); }

private:
  PlatformConfig config_values;
  std::unique_ptr<VerilatedContext> context;
  std::unique_ptr<VTop> dut;
#if defined(EMU_HAS_TRACE)
  std::unique_ptr<TraceFile> waveform;
#endif
};

VerilatorPlatform::VerilatorPlatform(const PlatformConfig &config, int argc,
                                     char **argv)
    : config_values(config) {
  context = std::make_unique<VerilatedContext>();
  context->commandArgs(argc, argv);
  // Let Session handle $stop via gotError() instead of aborting before replay.
  context->fatalOnError(false);
#if defined(EMU_HAS_TRACE)
  // Tracing must be enabled before reset, even if the file opens on replay.
  if (config_values.dump_wave) {
    context->traceEverOn(true);
  }
#endif
  dut = std::make_unique<VTop>(context.get());
}

void VerilatorPlatform::reset() {
  dut->reset = 1;
  for (uint32_t cycle = 0; cycle < config_values.reset_cycles; ++cycle) {
    tick();
    if (has_finished() || has_error())
      break;
  }
  dut->reset = 0;
}

void VerilatorPlatform::open_waveform() {
#if defined(EMU_HAS_TRACE)
  if (!config_values.dump_wave || waveform) {
    return;
  }
  std::string path = config_values.wave_path;
  if (path.empty()) {
#if defined(EMU_TRACE_FST)
    path = "wave.fst";
#else
    path = "wave.vcd";
#endif
  }
  waveform = std::make_unique<TraceFile>();
  dut->trace(waveform.get(), 99);
  waveform->open(path.c_str());
  if (!waveform->isOpen())
    throw std::runtime_error("cannot open waveform file: " + path);
#endif
}

void VerilatorPlatform::tick() {
  dut->clock = 0;
  dut->eval();
#if defined(EMU_HAS_TRACE)
  if (waveform && config_values.dump_wave_full) {
    waveform->dump(context->time());
  }
#endif
  context->timeInc(1);

  dut->clock = 1;
  dut->eval();
#if defined(EMU_HAS_TRACE)
  if (waveform) {
    waveform->dump(context->time());
  }
#endif
  context->timeInc(1);
}

} // namespace

void PlatformConfig::register_options(OptionSet &options) {
  options.add("reset-cycles", &reset_cycles,
              "reset for N cycles before the main loop (default 50)");
  options.add(
      "dump-wave", &dump_wave,
      "record rising edges (with --lightsss, only during error replay)");
  options.add("dump-wave-full", &dump_wave_full,
              "record both half-cycles; requires --dump-wave");
  options.add("wave-path", &wave_path, "waveform output path");
}

std::unique_ptr<Platform> create_platform(const PlatformConfig &config,
                                          int argc, char **argv) {
  return std::make_unique<VerilatorPlatform>(config, argc, argv);
}
