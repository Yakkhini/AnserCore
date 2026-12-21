/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#ifdef CONFIG_DRAM_BACKEND_DRAMSIM3

#include <cstdint>
#include <filesystem>
#include <fstream>
#include <memory>
#include <stdexcept>
#include <string>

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
  explicit DRAMSim3Model(const DRAMSim3Config &config);

  bool request(uint64_t address, bool is_write, uint32_t id) override;
  void tick() override { model->tick(); }
  bool complete(bool is_write, uint32_t *id) override;

private:
  std::unique_ptr<CoDRAMsim3> model;
};

struct DRAMMetadata {
  uint32_t id;
};

DRAMSim3Model::DRAMSim3Model(const DRAMSim3Config &config) {
  if (config.ini_path.empty())
    throw std::invalid_argument("missing --dramsim3-ini");
  if (config.output_dir.empty())
    throw std::invalid_argument("missing --dramsim3-outdir");

  // DRAMsim3 aborts if it cannot load its configuration.
  if (std::ifstream(config.ini_path).peek() == std::char_traits<char>::eof())
    throw std::runtime_error("cannot read DRAMSim3 config file " +
                             config.ini_path);
  std::filesystem::create_directory(config.output_dir);
  model =
      std::make_unique<ComplexCoDRAMsim3>(config.ini_path, config.output_dir);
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
