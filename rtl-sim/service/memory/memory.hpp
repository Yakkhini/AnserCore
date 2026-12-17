/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_MEMORY_HPP
#define SIM_SERVICE_MEMORY_HPP

#include <cstdint>
#include <memory>
#include <string>
#include <vector>

#include "service/service.hpp"

class DRAMModel;
class OptionSet;

struct MemoryConfig {
  std::string ram_size = "256MB";
  std::string image_path;
#ifdef EMU_DRAMSIM3
  std::string ini_path;
  std::string output_dir;
#endif
};

class MemoryService final : public SimService {
public:
  explicit MemoryService(MemoryConfig settings);
  ~MemoryService() override;

  const char *name() const override { return "memory"; }
  bool on_rising_edge() override;

  // The offset is the first byte of a 64-byte line.
  unsigned char accept(uint64_t offset, unsigned int id,
                       unsigned char is_write);
  // The offset identifies an 8-byte-aligned word.
  void write_word(uint64_t offset, uint64_t data, unsigned char strobe);
  uint64_t read_word(uint64_t offset);
  // 0 means no response. Otherwise bit 32 is set and bits [31:0] are the ID.
  uint64_t take_response(unsigned char is_write);
  const uint8_t *get_image() const {
    return reinterpret_cast<const uint8_t *>(words.data());
  }
  uint64_t ram_bytes() const { return words.size() * sizeof(uint64_t); }
  uint64_t get_image_bytes() const { return image_bytes; }

private:
  void check_config();
  bool parse_ram_size(uint64_t *bytes);
  bool load_image();
  bool get_word_index(uint64_t offset, uint64_t *index) const;

  MemoryConfig config_values;
  std::vector<uint64_t> words;
  uint64_t image_bytes = 0;
  std::unique_ptr<DRAMModel> dram;
  bool failed = false;
};

MemoryService *current_memory();

void register_memory_options(OptionSet &options);
std::unique_ptr<SimService> create_memory();

#endif
