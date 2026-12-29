/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/models.hpp"

#include "session/options.hpp"

#include <charconv>
#include <cstddef>
#include <limits>
#include <stdexcept>
#include <string_view>

namespace {

std::size_t parse_ram_size(const std::string &text) {
  constexpr auto LIMIT = std::numeric_limits<std::ptrdiff_t>::max();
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

  if (error != std::errc{} || value == 0 || scale == 0 || value > LIMIT / scale)
    throw std::invalid_argument("invalid --ram-size " + text);
  return value * scale;
}

} // namespace

void ModelConfig::register_options(OptionSet &options) {
  options.add("ram-size", &ram_size,
              "functional RAM size, for example 256MB (default 256MB)");
  dram.register_options(options);
}

Models::Models(const ModelConfig &config)
    : memory(parse_ram_size(config.ram_size)), mmu(memory),
#ifdef CONFIG_SOFT_BACKEND
      backend({memory, mmu, clint, plic, uart}, PMAParams::RAM_BASE),
#endif
      dram(create_dram(config.dram)) {
}
