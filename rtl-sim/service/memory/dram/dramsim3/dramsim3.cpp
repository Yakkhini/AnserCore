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

#include "cosimulation.h"
#include "service/memory/dram/dram.hpp"

namespace {

class DRAMSim3Model final : public DRAMModel {
public:
  DRAMSim3Model(std::string ini_path, std::string output_dir);

  bool accept(uint64_t address, bool is_write) override {
    return model->will_accept(address, is_write);
  }
  bool request(uint64_t address, bool is_write, uint32_t id) override;
  void tick() override { model->tick(); }
  bool complete(bool is_write, uint32_t *id) override;

private:
  std::unique_ptr<CoDRAMsim3> model;
};

struct DRAMMetadata {
  uint32_t id;
};

DRAMSim3Model::DRAMSim3Model(std::string ini_path, std::string output_dir) {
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

std::unique_ptr<DRAMModel> create_dram(const std::string &ini_path,
                                       const std::string &output_dir) {
  return std::make_unique<DRAMSim3Model>(ini_path, output_dir);
}

#endif
