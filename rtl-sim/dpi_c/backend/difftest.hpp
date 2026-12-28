/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "model/backend/types.hpp"

class DiffTest;
class SoftBackend;

void check_backend(DiffTest &diff, const SoftBackend &backend,
                   const StepRequest &request, const StepResult &step,
                   PrivilegeMode mode);
