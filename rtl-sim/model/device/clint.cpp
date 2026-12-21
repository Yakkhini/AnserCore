/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/device/clint.hpp"

namespace {
constexpr uint64_t MSIP = 0x0000;
constexpr uint64_t MTIMECMP = 0x4000;
constexpr uint64_t MTIME = 0xbff8;
constexpr unsigned TICKS_PER_MTIME = 128;
} // namespace

bool SoftCLINT::valid_access(uint64_t offset, unsigned bytes) {
  switch (offset) {
  case MSIP:
  case MTIMECMP + 4:
  case MTIME + 4:
    return bytes == 4;
  case MTIMECMP:
  case MTIME:
    return bytes == 4 || bytes == 8;
  default:
    return false;
  }
}

bool SoftCLINT::read(uint64_t offset, unsigned bytes, uint64_t &data) const {
  if (!valid_access(offset, bytes))
    return false;
  if (offset == MSIP) {
    data = msip;
    return true;
  }
  data = offset < MTIME ? mtimecmp : mtime;
  if (bytes == 4)
    data = static_cast<uint32_t>(data >> ((offset & 4) * 8));
  return true;
}

bool SoftCLINT::write(uint64_t offset, unsigned bytes, uint64_t data) {
  if (!valid_access(offset, bytes))
    return false;
  if (offset == MSIP) {
    msip = data & 1;
    return true;
  }
  uint64_t &reg = offset < MTIME ? mtimecmp : mtime;
  if (bytes == 8) {
    reg = data;
  } else {
    // A split timer write must preserve the other half.
    unsigned shift = (offset & 4) * 8;
    uint64_t mask = uint64_t{UINT32_MAX} << shift;
    reg = (reg & ~mask) | ((data << shift) & mask);
  }
  return true;
}

void SoftCLINT::tick() {
  if (++divider == TICKS_PER_MTIME) {
    divider = 0;
    ++mtime;
  }
}
