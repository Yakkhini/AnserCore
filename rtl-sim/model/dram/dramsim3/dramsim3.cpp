/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <ansercore/autoconf.h>

#ifdef CONFIG_DRAM_BACKEND_DRAMSIM3

#include <cstdint>
#include <filesystem>
#include <fstream>
#include <memory>
#include <stdexcept>

#include "cosimulation.h"
#include "model/dram/config.hpp"
#include "model/dram/dram.hpp"
#include "simulation/options.hpp"

struct DRAMModel::Impl {
  explicit Impl(const DRAMConfig &config)
      : model(config.ini_path, config.output_dir) {}

  ComplexCoDRAMsim3 model;
};

namespace {

struct DRAMMetadata {
  uint32_t id;
};

} // namespace

DRAMModel::DRAMModel(const DRAMConfig &config) {
  if (config.ini_path.empty())
    throw std::invalid_argument("missing --dramsim3-ini");
  if (config.output_dir.empty())
    throw std::invalid_argument("missing --dramsim3-outdir");

  // DRAMsim3 aborts if it cannot load its configuration.
  if (std::ifstream(config.ini_path).peek() == std::char_traits<char>::eof())
    throw std::runtime_error("cannot read DRAMSim3 config file " +
                             config.ini_path);
  std::filesystem::create_directory(config.output_dir);
  impl = std::make_unique<Impl>(config);
}

DRAMModel::~DRAMModel() = default;

void DRAMModel::tick() { impl->model.tick(); }

bool DRAMModel::request(uint64_t address, bool is_write, uint32_t id) {
  if (!impl->model.will_accept(address, is_write)) {
    return false;
  }
  auto *metadata = new DRAMMetadata;
  metadata->id = id;
  auto *dram_request = new CoDRAMRequest(address, is_write, metadata);
  if (!impl->model.add_request(dram_request)) {
    delete metadata;
    delete dram_request;
    return false;
  }
  return true;
}

bool DRAMModel::complete(bool is_write, uint32_t *id) {
  CoDRAMResponse *response = is_write ? impl->model.check_write_response()
                                      : impl->model.check_read_response();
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

void DRAMConfig::register_options(OptionSet &options) {
  options.add("dramsim3-ini", &ini_path, "DRAMSim3 configuration file");
  options.add("dramsim3-outdir", &output_dir, "DRAMSim3 output directory");
}

#endif
