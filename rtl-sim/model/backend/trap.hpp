/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>

namespace backend {

struct HartState;

uint64_t pending_interrupt(const HartState &hart);
// Save the current PC and trap state, then return the handler PC.
uint64_t raise_trap(HartState &hart, uint64_t cause, uint64_t tval);

} // namespace backend
