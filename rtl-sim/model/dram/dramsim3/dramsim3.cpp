/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifdef EMU_DRAMSIM3

#include <sys/stat.h>

#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>

#include "cosimulation.h"
#include "model/dram/dram.hpp"
#include "session/options.hpp"

namespace {

struct DRAMSim3Config {
  std::string ini_path;
  std::string output_dir;
};

DRAMSim3Config settings;

class DRAMSim3Model final : public DRAMModel {
public:
  explicit DRAMSim3Model(DRAMSim3Config config);

  bool request(uint64_t address, bool is_write, uint32_t id) override;
  void tick() override { model->tick(); }
  bool complete(bool is_write, uint32_t *id) override;

private:
  std::unique_ptr<CoDRAMsim3> model;
};

struct DRAMMetadata {
  uint32_t id;
};

DRAMSim3Model::DRAMSim3Model(DRAMSim3Config config) {
  auto &[ini_path, output_dir] = config;
  if (ini_path.empty()) {
    throw std::runtime_error("missing --dramsim3-ini");
  }
  FILE *file = std::fopen(ini_path.c_str(), "r");
  if (file == nullptr) {
    throw std::runtime_error("cannot open DRAMSim3 config file " + ini_path);
  }
  std::fclose(file);
  if (output_dir.empty()) {
    throw std::runtime_error("missing --dramsim3-outdir");
  }
  if (mkdir(output_dir.c_str(), 0755) != 0 && errno != EEXIST) {
    throw std::runtime_error("cannot create DRAMSim3 output directory " +
                             output_dir);
  }
  model = std::make_unique<ComplexCoDRAMsim3>(std::move(ini_path),
                                              std::move(output_dir));
}

bool DRAMSim3Model::request(uint64_t address, bool is_write, uint32_t id) {
  if (!model->will_accept(address, is_write)) {
    return false;
  }
  auto *metadata = new DRAMMetadata;
  metadata->id = id;
  auto *dram_request = new CoDRAMRequest(address, is_write, metadata);
  if (!model->add_request(dram_request)) {
    delete metadata;
    delete dram_request;
    return false;
  }
  return true;
}

bool DRAMSim3Model::complete(bool is_write, uint32_t *id) {
  CoDRAMResponse *response =
      is_write ? model->check_write_response() : model->check_read_response();
  if (response == nullptr) {
    return false;
  }
  auto *metadata = static_cast<DRAMMetadata *>(response->req->meta);
  *id = metadata->id;
  delete metadata;
  delete response->req;
  delete response;
  return true;
}

} // namespace

void register_dram_options(OptionSet &options) {
  options.add("dramsim3-ini", &settings.ini_path,
              "DRAMSim3 configuration file");
  options.add("dramsim3-outdir", &settings.output_dir,
              "DRAMSim3 output directory");
}

std::unique_ptr<DRAMModel> create_dram() {
  return std::make_unique<DRAMSim3Model>(settings);
}

#endif
