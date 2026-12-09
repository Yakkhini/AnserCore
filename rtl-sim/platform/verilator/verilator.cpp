/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <verilated.h>

#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>

#include "VTop.h"
#include "platform/platform.hpp"
#include "service/lightsss/lightsss.hpp"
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

struct Config {
  uint32_t reset_cycles = 50;
  bool dump_wave = false;
  bool dump_wave_full = false;
  std::string wave_path;
};

Config default_config;

class VerilatorPlatform;

VerilatorPlatform *current_platform = nullptr;

class VerilatorPlatform final : public Platform {
public:
  VerilatorPlatform(Config parsed, int argc, char **argv);
  ~VerilatorPlatform() override;

  void tick() override;
  bool has_finished() override { return context->gotFinish(); }
  bool has_error() override { return context->gotError(); }
  void finish() override {
    std::printf("simulation time: %" PRIu64 "\n", context->time());
  }
  void open_requested_waveform();
  void at_clone() { dut->atClone(); }

private:
  Config config_values;
  std::unique_ptr<VerilatedContext> context;
  std::unique_ptr<VTop> dut;
#if defined(EMU_HAS_TRACE)
  bool open_waveform_file();
  std::unique_ptr<TraceFile> waveform;
#endif
};

VerilatorPlatform::VerilatorPlatform(Config parsed, int argc, char **argv)
    : config_values(std::move(parsed)) {
  context = std::make_unique<VerilatedContext>();
  context->commandArgs(argc, argv);
#if defined(EMU_HAS_TRACE)
  if (config_values.dump_wave) {
    context->traceEverOn(true);
  }
#endif
  dut = std::make_unique<VTop>(context.get());
#if defined(EMU_HAS_TRACE)
  if (config_values.dump_wave && !is_lightsss_enabled()) {
    open_requested_waveform();
  }
#endif

  dut->reset = 1;
  for (uint32_t cycle = 0; cycle < config_values.reset_cycles; ++cycle) {
    tick();
  }
  dut->reset = 0;
  current_platform = this;
}

VerilatorPlatform::~VerilatorPlatform() {
  if (current_platform == this) {
    current_platform = nullptr;
  }
}

void VerilatorPlatform::open_requested_waveform() {
#if defined(EMU_HAS_TRACE)
  if (!config_values.dump_wave || waveform) {
    return;
  }
  if (!open_waveform_file()) {
    throw std::runtime_error("cannot open waveform file");
  }
#endif
}

void VerilatorPlatform::tick() {
  dut->clock = 0;
  dut->eval();
#if defined(EMU_HAS_TRACE)
  if (waveform) {
    if (default_config.dump_wave_full) {
      waveform->dump(context->time());
    }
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

#if defined(EMU_HAS_TRACE)
bool VerilatorPlatform::open_waveform_file() {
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
  if (waveform->isOpen()) {
    return true;
  }
  std::fprintf(stderr, "cannot open waveform file: %s\n", path.c_str());
  return false;
}
#endif

} // namespace

void open_waveform() {
  if (current_platform != nullptr) {
    current_platform->open_requested_waveform();
  }
}

void at_clone() {
  if (current_platform != nullptr) {
    current_platform->at_clone();
  }
}

void register_platform_options(OptionSet &options) {
  default_config = Config{};
  options.add("reset-cycles", &default_config.reset_cycles,
              "reset for N cycles before the main loop (default 50)");
  options.add("dump-wave", &default_config.dump_wave,
              "enable waveform tracing; records the rising edge");
  options.add("dump-wave-full", &default_config.dump_wave_full,
              "record both half-cycles; requires --dump-wave");
  options.add("wave-path", &default_config.wave_path, "waveform output path");
}

std::unique_ptr<Platform> create_platform(int argc, char **argv) {
  return std::make_unique<VerilatorPlatform>(default_config, argc, argv);
}
