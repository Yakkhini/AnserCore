/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

// External levels sampled before the hart steps, excluding software-pending
// bits.
struct HartInputs {
  uint64_t time;
  uint64_t device_mip;
};
