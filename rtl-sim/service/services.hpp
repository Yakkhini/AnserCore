/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/memory/memory.hpp"

#include <memory>
#include <vector>

struct Services {
  Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  bool on_rising_edge();
  void finish(bool error);

  MemoryService memory;

private:
  std::unique_ptr<SimService> lightsss;
  // Non-owning pointers in callback order. Services stay at fixed addresses.
  std::vector<SimService *> active;
};
