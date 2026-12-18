/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/memory/memory.hpp"

#include <charconv>
#include <cstring>
#include <fstream>
#include <stdexcept>
#include <string_view>

#include "session/options.hpp"

namespace {

MemoryConfig settings;

std::size_t parse_ram_size(const std::string &text, std::size_t limit) {
  std::size_t value = 0;
  auto last = text.data() + text.size();
  auto [end, error] = std::from_chars(text.data(), last, value);
  std::string_view unit(end, last - end);
  std::size_t scale = 0;
  if (unit.empty() || unit == "B" || unit == "b")
    scale = 1;
  else if (unit == "KB" || unit == "kb")
    scale = 1024;
  else if (unit == "MB" || unit == "mb")
    scale = 1024 * 1024;
  else if (unit == "GB" || unit == "gb")
    scale = 1024 * 1024 * 1024;

  if (error != std::errc{} || value == 0 || scale == 0 || value > limit / scale)
    throw std::invalid_argument("invalid --ram-size " + text);
  return value * scale;
}

} // namespace

MemoryService::MemoryService(const MemoryConfig &config) {
  if (config.image_path.empty())
    throw std::invalid_argument("missing --image");

  auto capacity = parse_ram_size(config.ram_size, bytes.max_size());
  std::ifstream image(config.image_path, std::ios::binary | std::ios::ate);
  if (!image)
    throw std::runtime_error("cannot open image " + config.image_path);

  std::streamoff size = image.tellg();
  if (size < 0)
    throw std::runtime_error("cannot determine image size " +
                             config.image_path);
  image_bytes = static_cast<uint64_t>(size);
  if (image_bytes > capacity)
    throw std::runtime_error("image exceeds RAM size: " + config.image_path);

  bytes.resize(capacity);
  image.seekg(0);
  if (!image.read(reinterpret_cast<char *>(bytes.data()), size))
    throw std::runtime_error("cannot read image " + config.image_path);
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
