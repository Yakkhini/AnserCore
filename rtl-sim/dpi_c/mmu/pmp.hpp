/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <ansercore/autoconf.h>

// MMUControl carries all RV64 PMP slots, even when only a prefix is active.
namespace dpi {
constexpr unsigned PMP_ENTRIES = 64;
constexpr unsigned PMP_CFG_WORDS = PMP_ENTRIES / 8;
static_assert(CONFIG_PMP_ENTRIES <= PMP_ENTRIES);
} // namespace dpi
