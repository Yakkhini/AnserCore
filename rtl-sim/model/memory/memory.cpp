/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/memory/memory.hpp"

#include <cstring>

bool Memory::contains(uint64_t offset, std::size_t len) const {
  return offset <= bytes.size() && len <= bytes.size() - offset;
}

bool Memory::read(uint64_t offset, std::size_t len, void *data) const {
  if (!contains(offset, len))
    return false;
  if (len != 0)
    std::memcpy(data, bytes.data() + offset, len);
  return true;
}

bool Memory::write(uint64_t offset, std::size_t len, const void *data) {
  if (!contains(offset, len))
    return false;
  if (len != 0)
    std::memcpy(bytes.data() + offset, data, len);
  return true;
}
