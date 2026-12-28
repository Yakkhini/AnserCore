/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/comparator.hpp"

#include "service/difftest/ref/ref.hpp"

#include <map>
#include <sstream>
#include <stdexcept>

namespace difftest {

CsrState CompareOptions::default_csr_masks() {
  CsrState masks{};
#define DIFFTEST_CSR(addr, name, mask) masks.name = mask;
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  masks.pmpcfg.fill(UINT64_MAX);
  masks.pmpaddr.fill(UINT64_MAX);
  return masks;
}

void Comparator::check(const char *name, uint64_t actual, uint64_t expected,
                       int index) const {
  if (actual == expected)
    return;
  std::ostringstream error;
  error << "DiffTest step " << step << " pc=0x" << std::hex << pc;
  if (insn)
    error << " inst=0x" << *insn;
  error << ": " << name;
  if (index >= 0)
    error << std::dec << index;
  error << std::hex << " DUT=0x" << actual << " REF=0x" << expected;
  throw std::runtime_error(error.str());
}

void Comparator::compare_trap(const std::optional<Trap> &dut,
                              const std::optional<Trap> &ref) const {
  check("trap", dut.has_value(), ref.has_value());
  if (dut && ref) {
    check("trap cause", dut->cause, ref->cause);
    check("trap epc", dut->epc, ref->epc);
  }
}

void Comparator::compare_observation(const char *name,
                                     std::optional<uint32_t> dut,
                                     std::optional<uint32_t> ref) const {
  if (!dut || !ref)
    throw std::runtime_error("DiffTest step " + std::to_string(step) +
                             (!dut ? ": DUT missing " : ": REF missing ") +
                             name);
  check(name, *dut, *ref);
}

namespace {

void validate_store(const MemoryWrite &write) {
  if (!write.bytes || write.bytes > sizeof(write.data) ||
      write.bytes - 1 > UINT64_MAX - write.addr)
    throw std::invalid_argument("DiffTest: invalid RAM write");
}

// Compare the bytes written by an event, independent of how either side
// split a misaligned or cross-page access.
std::map<uint64_t, uint8_t>
written_bytes(const std::vector<MemoryWrite> &writes) {
  std::map<uint64_t, uint8_t> bytes;
  for (const auto &write : writes) {
    validate_store(write);
    for (std::size_t i = 0; i < write.bytes; ++i)
      if (!bytes.emplace(write.addr + i, uint8_t(write.data >> (8 * i))).second)
        throw std::invalid_argument("DiffTest: overlapping RAM writes");
  }
  return bytes;
}

} // namespace

void Comparator::compare_stores(const std::vector<MemoryWrite> &dut,
                                const std::vector<MemoryWrite> &ref) const {
  if (dut.empty() && ref.empty())
    return;
  if (dut.size() == 1 && ref.size() == 1) {
    const auto &actual = dut.front();
    const auto &expected = ref.front();
    validate_store(actual);
    check("store address", actual.addr, expected.addr);
    check("store size", actual.bytes, expected.bytes);
    uint64_t mask = UINT64_MAX >> (8 * (sizeof(actual.data) - actual.bytes));
    check("store data", actual.data & mask, expected.data & mask);
    return;
  }

  auto actual = written_bytes(dut);
  auto expected = written_bytes(ref);
  check("store byte count", actual.size(), expected.size());
  auto it = expected.begin();
  for (auto [addr, data] : actual) {
    check("store address", addr, it->first);
    check("store data", data, it->second);
    ++it;
  }
}

void Comparator::compare_writes(const RegisterWrites &writes, const Ref &ref,
                                const CsrState &masks) const {
  if (const auto &rd = writes.gpr) {
    if (rd->index == 0)
      throw std::invalid_argument("DiffTest: write to x0");
    check("x", rd->value, ref.gpr(rd->index), rd->index);
  }
  if (const auto &rd = writes.fpr)
    check("f", rd->value, ref.fpr(rd->index), rd->index);
  for (auto [addr, value] : writes.csr) {
    auto mask = masks.get(addr).value_or(0);
    if (!mask)
      continue;
    auto expected = ref.csr(addr);
    if (!expected)
      throw std::runtime_error("DiffTest: REF missing CSR " +
                               std::to_string(addr));
    check("csr", value & mask, *expected & mask, addr);
  }
}

void Comparator::compare_state(const ArchState &actual,
                               const ArchState &expected,
                               const CsrState &masks) const {
  if (actual.pc) {
    if (!expected.pc)
      throw std::runtime_error("DiffTest: REF missing post-event PC");
    check("pc", *actual.pc, *expected.pc);
  }
  for (unsigned i = 0; i < 32; ++i) {
    check("x", actual.gpr[i], expected.gpr[i], i);
    check("f", actual.fpr[i], expected.fpr[i], i);
  }
  check("priv", actual.priv, expected.priv);
#define DIFFTEST_CSR(addr, name, mask)                                         \
  check(#name, actual.csr.name & masks.name, expected.csr.name & masks.name);
#include "service/difftest/csrs.def"
#undef DIFFTEST_CSR
  for (unsigned i = 0; i < actual.csr.pmpcfg.size(); ++i)
    check("pmpcfg", actual.csr.pmpcfg[i] & masks.pmpcfg[i],
          expected.csr.pmpcfg[i] & masks.pmpcfg[i], 2 * i);
  for (unsigned i = 0; i < actual.csr.pmpaddr.size(); ++i)
    check("pmpaddr", actual.csr.pmpaddr[i] & masks.pmpaddr[i],
          expected.csr.pmpaddr[i] & masks.pmpaddr[i], i);
}

} // namespace difftest
