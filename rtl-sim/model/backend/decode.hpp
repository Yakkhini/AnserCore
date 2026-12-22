/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/exec.hpp"

namespace backend {

using Execute = ExecResult (*)(ExecContext &ctx);
Execute decode(uint32_t inst);

} // namespace backend
