/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/types.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <vector>

struct RefPort;

namespace difftest {

// Only borrowed during construction. Copy the image to the start of REF RAM.
struct RefConfig {
  struct Region {
    uint64_t base;
    std::size_t size;
  };

  Region ram;
  const uint8_t *image;
  std::size_t image_bytes;
  std::vector<Region> mmio;
};

} // namespace difftest

// The reference fetches from its own RAM. Only external inputs and the
// response to a matching MMIO request may come from the DUT.
class Ref {
public:
  Ref(const difftest::RefConfig &config, RefPort &port);
  ~Ref();

  void reset(uint64_t reset_pc);
  void set_inputs(const difftest::ExternalInputs &inputs);
  void step(); // Advance to the next retirement or trap, never a waiting cycle.
  uint64_t pc() const;
  difftest::ArchState get_state() const;

private:
  struct Impl;
  std::unique_ptr<Impl> impl;
};
