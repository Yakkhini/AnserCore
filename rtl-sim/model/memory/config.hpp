/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstddef>
#include <string>

class OptionSet;

class MemoryConfig {
public:
  void register_options(OptionSet &options);
  std::size_t size_bytes() const;

private:
  std::string ram_size = "256MB";
};
