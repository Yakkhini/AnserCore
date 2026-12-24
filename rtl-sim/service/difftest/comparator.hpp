/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/ref/ref.hpp"

namespace difftest {

// Throw once with the first differing field and the instruction that caused it.
void compare(uint64_t step, const DiffEvent &dut, const DiffEvent &ref,
             const IsaState &actual, const IsaState &expected);

} // namespace difftest
