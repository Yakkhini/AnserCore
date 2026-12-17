/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/mmu/mmu.hpp"

struct Models {
  explicit Models(MemoryService &memory) : mmu(memory) {}

  SoftMMU mmu;
};
