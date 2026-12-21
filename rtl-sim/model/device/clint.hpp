/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

// Single-hart CLINT. Offsets are relative to the device, in bytes.
class SoftCLINT {
public:
  bool read(uint64_t offset, unsigned bytes, uint64_t &data) const;
  bool write(uint64_t offset, unsigned bytes, uint64_t data);

  void tick();
  uint64_t time() const { return mtime; }
  bool software_pending() const { return msip; }
  bool timer_pending() const { return mtime >= mtimecmp; }

private:
  static bool valid_access(uint64_t offset, unsigned bytes);

  bool msip = false;
  uint64_t mtimecmp = UINT64_MAX;
  uint64_t mtime = 0;
  unsigned divider = 0;
};
