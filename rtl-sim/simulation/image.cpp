/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "simulation/image.hpp"

#include "model/memory/memory.hpp"

#include <cstdint>
#include <fstream>
#include <stdexcept>

void load_image(const std::string &path, Memory &memory) {
  if (path.empty())
    throw std::invalid_argument("missing --image");

  std::ifstream image(path, std::ios::binary | std::ios::ate);
  if (!image)
    throw std::runtime_error("cannot open image " + path);

  std::streamoff size = image.tellg();
  if (size < 0)
    throw std::runtime_error("cannot determine image size " + path);
  if (static_cast<uint64_t>(size) > memory.size())
    throw std::runtime_error("image exceeds RAM size: " + path);

  image.seekg(0);
  if (!image.read(reinterpret_cast<char *>(memory.data()), size))
    throw std::runtime_error("cannot read image " + path);
}
