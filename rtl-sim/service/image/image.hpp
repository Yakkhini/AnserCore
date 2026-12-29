/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <string>

class Memory;
class OptionSet;

struct ImageConfig {
  std::string path;

  void register_options(OptionSet &options);
};

void load_image(const ImageConfig &config, Memory &memory);
