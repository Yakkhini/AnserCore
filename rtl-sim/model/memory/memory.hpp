/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstddef>
#include <cstdint>
#include <vector>

class Memory {
public:
  explicit Memory(std::size_t size) : bytes(size) {}

  std::size_t size() const { return bytes.size(); }
  // Contiguous storage for bulk initialization before simulation starts.
  uint8_t *data() { return bytes.data(); }

  // Byte offsets relative to RAM, with no alignment requirement.
  // Return true on success, false for an out-of-range transfer with no copy.
  // The caller supplies a valid, non-overlapping buffer of at least len bytes.
  // Empty transfers allow offset == size() and do not use data.
  [[nodiscard]] bool contains(uint64_t offset, std::size_t len) const;
  [[nodiscard]] bool read(uint64_t offset, std::size_t len, void *data) const;
  [[nodiscard]] bool write(uint64_t offset, std::size_t len, const void *data);

private:
  std::vector<uint8_t> bytes;
};
