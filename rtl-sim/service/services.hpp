/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <autoconf.h>

#ifdef CONFIG_DIFFTEST_RVISS
#include "service/difftest/difftest.hpp"
#endif
#include "service/lightsss/lightsss.hpp"
#include "service/memory/memory.hpp"
#include "service/watchdog/watchdog.hpp"

#include <memory>

class OptionSet;

void register_service_options(OptionSet &options);

struct Services {
  Services();
  Services(const Services &) = delete;
  Services &operator=(const Services &) = delete;
  Services(Services &&) = delete;
  Services &operator=(Services &&) = delete;

  Memory memory;
  std::unique_ptr<LightSSS> lightsss;
  Watchdog watchdog;
#ifdef CONFIG_DIFFTEST_RVISS
  std::unique_ptr<DiffTest> difftest;
#endif
};
