/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SERVICE_MEMORY_HPP
#define SIM_SERVICE_MEMORY_HPP

#include <cstddef>
#include <cstdint>
#include <string>
#include <vector>

#include "service/service.hpp"

class OptionSet;

struct MemoryConfig {
  std::string ram_size = "256MB";
  std::string image_path;
};

class MemoryService final : public SimService {
public:
  explicit MemoryService(MemoryConfig settings);

  const char *name() const override { return "memory"; }
  bool on_rising_edge() override { return true; }

  // Byte offsets relative to RAM, with no alignment requirement.
  // Return true on success, false for an out-of-range transfer with no copy.
  // The caller supplies a valid, non-overlapping buffer of at least len bytes.
  // Empty transfers allow offset == ram_bytes() and do not use data.
  [[nodiscard]] bool contains(uint64_t offset, std::size_t len) const;
  [[nodiscard]] bool read(uint64_t offset, std::size_t len, void *data) const;
  [[nodiscard]] bool write(uint64_t offset, std::size_t len, const void *data);

  const uint8_t *get_image() const { return bytes.data(); }
  uint64_t ram_bytes() const { return bytes.size(); }
  uint64_t get_image_bytes() const { return image_bytes; }

private:
  void check_config();
  bool parse_ram_size(uint64_t *capacity);
  bool load_image();

  MemoryConfig config_values;
  std::vector<uint8_t> bytes;
  uint64_t image_bytes = 0;
};

void register_memory_options(OptionSet &options);
MemoryService create_memory();

#endif
