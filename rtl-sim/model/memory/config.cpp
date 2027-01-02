/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/memory/config.hpp"

#include "simulation/options.hpp"

#include <charconv>
#include <cstddef>
#include <limits>
#include <stdexcept>
#include <string_view>

void MemoryConfig::register_options(OptionSet &options) {
  options.add("ram-size", &ram_size,
              "functional RAM size, multiple of 4 KiB (default 256MB)");
}

std::size_t MemoryConfig::size_bytes() const {
  constexpr auto LIMIT = std::numeric_limits<std::ptrdiff_t>::max();
  std::size_t value = 0;
  auto last = ram_size.data() + ram_size.size();
  auto [end, error] = std::from_chars(ram_size.data(), last, value);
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

  if (error != std::errc{} || value == 0 || scale == 0 || value > LIMIT / scale)
    throw std::invalid_argument("invalid --ram-size " + ram_size);
  return value * scale;
}
