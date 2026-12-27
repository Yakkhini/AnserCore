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
#include <optional>
#include <vector>

class RefPort;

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
  unsigned max_va_bits = 39; // Maximum paged virtual address width of the DUT.
};

} // namespace difftest

// The reference fetches from its own RAM. Only external inputs and the
// response to a matching MMIO request may come from the DUT.
class Ref {
public:
  Ref(const difftest::RefConfig &config, RefPort &port);
  ~Ref();

  // Reset the hart, preserving initialized RAM.
  void reset(uint64_t reset_pc);
  void set_inputs(const difftest::ExternalInputs &inputs);
  // Between port.begin_step() and port.finish_step(), report exactly one
  // independent retirement or trap through RefPort.
  // Waiting cycles do not advance the reference.
  void step();

  // Read architectural values without executing a guest access. CSR addresses
  // outside the observed set return nullopt, distinct from a zero value.
  uint64_t pc() const;
  uint64_t privilege() const;
  uint64_t gpr(unsigned index) const;
  uint64_t fpr(unsigned index) const;
  std::optional<uint64_t> csr(uint16_t addr) const;
  difftest::ArchState get_state() const;

  // Physical RAM only. Reject empty or out-of-range transfers without partial
  // access. These bypass device callbacks and architectural store reporting.
  [[nodiscard]] bool read_memory(uint64_t pa, std::size_t bytes,
                                 void *data) const;
  [[nodiscard]] bool write_memory(uint64_t pa, std::size_t bytes,
                                  const void *data);

  // Raw instruction encoding, if available, immediately after retirement.
  std::optional<uint32_t> instruction() const;

private:
  struct Impl;
  std::unique_ptr<Impl> impl;
};
