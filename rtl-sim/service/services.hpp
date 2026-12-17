/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/memory/memory.hpp"

#include <memory>

struct Services {
  Services();
  bool on_rising_edge();
  void finish(bool error);

  MemoryService memory;

private:
  std::unique_ptr<SimService> lightsss;
};
