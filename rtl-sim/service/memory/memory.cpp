/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/memory/memory.hpp"

#include <sys/stat.h>

#include <cerrno>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <stdexcept>
#include <utility>

#include "service/memory/dram/dram.hpp"
#include "session/options.hpp"

namespace {

MemoryConfig settings;
MemoryService *active_instance = nullptr;

} // namespace

MemoryService *current_memory() { return active_instance; }

MemoryService::MemoryService(MemoryConfig parsed)
    : config_values(std::move(parsed)) {
  check_config();
  uint64_t ram_bytes = 0;
  if (!parse_ram_size(&ram_bytes)) {
    throw std::runtime_error("invalid --ram-size " + config_values.ram_size);
  }
  words.assign(static_cast<size_t>(ram_bytes / 8), 0);
  if (!load_image()) {
    throw std::runtime_error("failed to load image " +
                             config_values.image_path);
  }
#ifdef EMU_DRAMSIM3
  dram = create_dram(config_values.ini_path, config_values.output_dir);
#else
  dram = create_dram();
#endif
  active_instance = this;
}

void MemoryService::check_config() {
  if (config_values.image_path.empty()) {
    throw std::runtime_error("missing --image");
  }
  struct stat image_stat;
  if (stat(config_values.image_path.c_str(), &image_stat) != 0) {
    throw std::runtime_error("image path does not exist " +
                             config_values.image_path);
  }
  if (config_values.ram_size.empty() || config_values.ram_size[0] == '-') {
    throw std::runtime_error("invalid --ram-size");
  }
}

bool MemoryService::parse_ram_size(uint64_t *bytes) {
  errno = 0;
  char *end = nullptr;
  unsigned long long value =
      std::strtoull(config_values.ram_size.c_str(), &end, 10);
  if (errno != 0 || end == config_values.ram_size.c_str() || value == 0) {
    return false;
  }
  uint64_t scale = 1;
  if (std::strcmp(end, "") == 0 || std::strcmp(end, "B") == 0 ||
      std::strcmp(end, "b") == 0) {
    scale = 1;
  } else if (std::strcmp(end, "KB") == 0 || std::strcmp(end, "kb") == 0) {
    scale = 1024ull;
  } else if (std::strcmp(end, "MB") == 0 || std::strcmp(end, "mb") == 0) {
    scale = 1024ull * 1024ull;
  } else if (std::strcmp(end, "GB") == 0 || std::strcmp(end, "gb") == 0) {
    scale = 1024ull * 1024ull * 1024ull;
  } else {
    return false;
  }
  if (value > UINT64_MAX / scale) {
    return false;
  }
  uint64_t parsed = static_cast<uint64_t>(value) * scale;
  if (parsed % 8 != 0) {
    return false;
  }
  *bytes = parsed;
  return true;
}

bool MemoryService::load_image() {
  FILE *file = std::fopen(config_values.image_path.c_str(), "rb");
  if (file == nullptr) {
    return false;
  }
  if (std::fseek(file, 0, SEEK_END) != 0) {
    std::fclose(file);
    return false;
  }
  long size = std::ftell(file);
  if (size < 0 || std::fseek(file, 0, SEEK_SET) != 0) {
    std::fclose(file);
    return false;
  }
  uint64_t bytes = static_cast<uint64_t>(words.size()) * 8ull;
  if (static_cast<uint64_t>(size) > bytes) {
    std::fclose(file);
    return false;
  }
  size_t bytes_read =
      size == 0 ? 0
                : std::fread(words.data(), 1, static_cast<size_t>(size), file);
  std::fclose(file);
  if (bytes_read != static_cast<size_t>(size)) {
    return false;
  }
  image_bytes = static_cast<uint64_t>(size);
  return true;
}

MemoryService::~MemoryService() {
  if (active_instance == this) {
    active_instance = nullptr;
  }
}

bool MemoryService::get_word_index(uint64_t offset, uint64_t *index) const {
  if (words.empty() || offset % 8 != 0) {
    return false;
  }
  uint64_t word = offset / 8;
  if (word >= words.size()) {
    return false;
  }
  *index = word;
  return true;
}

void MemoryService::write_word(uint64_t offset, uint64_t data,
                               unsigned char strobe) {
  uint64_t index = 0;
  if (offset % 8 != 0) {
    std::fprintf(stderr,
                 "memory write is not 8-byte aligned: offset 0x%" PRIx64 "\n",
                 offset);
    failed = true;
    return;
  }
  if (!get_word_index(offset, &index)) {
    std::fprintf(stderr, "memory write out of range: offset 0x%" PRIx64 "\n",
                 offset);
    failed = true;
    return;
  }
  uint64_t mask = 0;
  for (int byte = 0; byte < 8; ++byte) {
    if ((strobe & (1u << byte)) != 0) {
      mask |= 0xffull << (8 * byte);
    }
  }
  words[static_cast<size_t>(index)] =
      (words[static_cast<size_t>(index)] & ~mask) | (data & mask);
}

uint64_t MemoryService::read_word(uint64_t offset) {
  uint64_t index = 0;
  if (offset % 8 != 0) {
    std::fprintf(stderr,
                 "memory read is not 8-byte aligned: offset 0x%" PRIx64 "\n",
                 offset);
    failed = true;
    return 0;
  }
  if (!get_word_index(offset, &index)) {
    std::fprintf(stderr, "memory read out of range: offset 0x%" PRIx64 "\n",
                 offset);
    failed = true;
    return 0;
  }
  return words[static_cast<size_t>(index)];
}

unsigned char MemoryService::accept(uint64_t offset, unsigned int id,
                                    unsigned char is_write) {
  constexpr uint64_t LINE_BYTES = 64;
  uint64_t bytes = static_cast<uint64_t>(words.size()) * 8ull;
  if (offset % LINE_BYTES != 0) {
    std::fprintf(
        stderr, "memory request is not 64-byte aligned: offset 0x%" PRIx64 "\n",
        offset);
    failed = true;
    return 0;
  }
  if (bytes < LINE_BYTES || offset > bytes - LINE_BYTES) {
    std::fprintf(stderr, "memory request out of range: offset 0x%" PRIx64 "\n",
                 offset);
    failed = true;
    return 0;
  }
  bool write = is_write != 0;
  if (!dram->accept(offset, write) ||
      !dram->request(offset, write, static_cast<uint32_t>(id))) {
    return 0;
  }
  return 1;
}

uint64_t MemoryService::take_response(unsigned char is_write) {
  uint32_t id = 0;
  if (!dram->complete(is_write != 0, &id)) {
    return 0;
  }
  return static_cast<uint64_t>(id) | (1ull << 32);
}

bool MemoryService::on_rising_edge() {
  dram->tick();
  return !failed;
}

void register_memory_options(OptionSet &options) {
#ifdef EMU_DRAMSIM3
  options.add("dramsim3-ini", &settings.ini_path,
              "DRAMSim3 configuration file");
  options.add("dramsim3-outdir", &settings.output_dir,
              "DRAMSim3 output directory");
#endif
  options.add("ram-size", &settings.ram_size,
              "functional RAM size, for example 256MB (default 256MB)");
  options.add("image", &settings.image_path,
              "raw binary loaded at the start of RAM (required)");
}

std::unique_ptr<SimService> create_memory() {
  return std::make_unique<MemoryService>(settings);
}
