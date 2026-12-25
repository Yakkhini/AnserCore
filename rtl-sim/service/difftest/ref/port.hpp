/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include "service/difftest/types.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>

// Synchronous memory callbacks from a scalar REF. Report protocol errors
// after returning from the C library; never touch real devices here.
struct RefPort {
  using Mmio = difftest::MmioAccess;

  std::optional<Mmio> response;
  std::array<difftest::StoreEvent, 2> stores{};
  std::size_t store_count = 0;
  bool used_mmio = false;
  const char *error = nullptr;

  void on_store(uint64_t pa, std::size_t bytes, uint64_t data) {
    if (used_mmio || store_count == stores.size()) {
      error = "too many reference transfers";
      return;
    }
    std::array<difftest::StoreEvent, 2> beats{};
    auto count = difftest::StoreEvent::split_write(pa, bytes, data, beats);
    if (!count || store_count + count > stores.size()) {
      error = "too many reference store beats";
      return;
    }
    for (std::size_t i = 0; i < count; ++i)
      stores[store_count++] = beats[i];
  }

  bool mmio_read(uint64_t pa, std::size_t bytes, uint64_t &data) {
    if (!match(Mmio::Kind::READ, pa, bytes))
      return false;
    data = response->data;
    return response->success;
  }

  bool mmio_write(uint64_t pa, std::size_t bytes, uint64_t data) {
    if (!match(Mmio::Kind::WRITE, pa, bytes))
      return false;
    // Bits above the transfer width are not part of the write.
    uint64_t mask = bytes == 8 ? UINT64_MAX : (uint64_t{1} << (8 * bytes)) - 1;
    if ((data & mask) != (response->data & mask)) {
      error = "MMIO write data mismatch";
      return false;
    }
    return response->success;
  }

private:
  bool match(Mmio::Kind kind, uint64_t pa, std::size_t bytes) {
    if (used_mmio || store_count || !response)
      error = "unexpected reference MMIO request";
    else if (response->kind != kind)
      error = "MMIO direction mismatch";
    else if (response->addr != pa)
      error = "MMIO address mismatch";
    else if (response->bytes != bytes)
      error = "MMIO width mismatch";
    if (error)
      return false;
    used_mmio = true;
    return true;
  }
};
