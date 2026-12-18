/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/memory/memory.hpp"

#include <sys/stat.h>

#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <stdexcept>
#include <utility>

#include "session/options.hpp"

namespace {

MemoryConfig settings;

} // namespace

MemoryService::MemoryService(MemoryConfig parsed)
    : config_values(std::move(parsed)) {
  check_config();
  uint64_t capacity = 0;
  if (!parse_ram_size(&capacity) || capacity > bytes.max_size()) {
    throw std::runtime_error("invalid --ram-size " + config_values.ram_size);
  }
  bytes.resize(capacity);
  if (!load_image()) {
    throw std::runtime_error("failed to load image " +
                             config_values.image_path);
  }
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

bool MemoryService::parse_ram_size(uint64_t *capacity) {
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
  *capacity = static_cast<uint64_t>(value) * scale;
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
  if (static_cast<uint64_t>(size) > ram_bytes()) {
    std::fclose(file);
    return false;
  }
  size_t bytes_read =
      size == 0 ? 0
                : std::fread(bytes.data(), 1, static_cast<size_t>(size), file);
  std::fclose(file);
  if (bytes_read != static_cast<size_t>(size)) {
    return false;
  }
  image_bytes = static_cast<uint64_t>(size);
  return true;
}

bool MemoryService::contains(uint64_t offset, std::size_t len) const {
  return offset <= bytes.size() && len <= bytes.size() - offset;
}

bool MemoryService::read(uint64_t offset, std::size_t len, void *data) const {
  if (!contains(offset, len))
    return false;
  if (len != 0)
    std::memcpy(data, bytes.data() + offset, len);
  return true;
}

bool MemoryService::write(uint64_t offset, std::size_t len, const void *data) {
  if (!contains(offset, len))
    return false;
  if (len != 0)
    std::memcpy(bytes.data() + offset, data, len);
  return true;
}

void register_memory_options(OptionSet &options) {
  options.add("ram-size", &settings.ram_size,
              "functional RAM size, for example 256MB (default 256MB)");
  options.add("image", &settings.image_path,
              "raw binary loaded at the start of RAM (required)");
}

MemoryService create_memory() { return MemoryService(settings); }
