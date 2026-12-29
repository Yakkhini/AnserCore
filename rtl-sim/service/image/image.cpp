/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/image/image.hpp"

#include "model/memory/memory.hpp"
#include "simulation/options.hpp"

#include <fstream>
#include <stdexcept>

void ImageConfig::register_options(OptionSet &options) {
  options.add("image", &path,
              "raw binary loaded at the start of RAM (required)");
}

void load_image(const ImageConfig &config, Memory &memory) {
  if (config.path.empty())
    throw std::invalid_argument("missing --image");

  std::ifstream image(config.path, std::ios::binary | std::ios::ate);
  if (!image)
    throw std::runtime_error("cannot open image " + config.path);

  std::streamoff size = image.tellg();
  if (size < 0)
    throw std::runtime_error("cannot determine image size " + config.path);
  if (static_cast<uint64_t>(size) > memory.size())
    throw std::runtime_error("image exceeds RAM size: " + config.path);

  image.seekg(0);
  if (!image.read(reinterpret_cast<char *>(memory.data()), size))
    throw std::runtime_error("cannot read image " + config.path);
}
