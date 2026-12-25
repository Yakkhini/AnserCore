/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "service/difftest/comparator.hpp"

#include <sstream>
#include <stdexcept>

namespace difftest {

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

void Comparator::compare_event(const HartEvent &dut,
                               const HartEvent &ref) const {
  check("pc", dut.pc, ref.pc);
  check("access kind", static_cast<unsigned>(dut.access.kind),
        static_cast<unsigned>(ref.access.kind));
  if (dut.access.kind != DataAccess::Kind::NONE) {
    check("address", dut.access.address, ref.access.address);
    check("width", dut.access.bytes, ref.access.bytes);
    check("access success", dut.access.success, ref.access.success);
    auto mask = dut.access.bytes >= 8 ? UINT64_MAX
                                      : (1ull << (8 * dut.access.bytes)) - 1;
    if (dut.access.kind != DataAccess::Kind::MMIO_READ || dut.access.success)
      check("data", dut.access.data & mask, ref.access.data & mask);
  }
  check("event", static_cast<unsigned>(dut.event),
        static_cast<unsigned>(ref.event));
  check("next pc", dut.next_pc, ref.next_pc);
}

void Comparator::compare_state(const IsaState &actual,
                               const IsaState &expected) const {
  check("pc", actual.pc, expected.pc);
  for (unsigned i = 0; i < 32; ++i) {
    check("x", actual.gpr[i], expected.gpr[i], i);
    check("f", actual.fpr[i], expected.fpr[i], i);
  }
#define CHECK(field) check(#field, actual.field, expected.field)
  CHECK(priv);
  CHECK(wfi_sleep);
  CHECK(mcycle);
  CHECK(minstret);
  CHECK(mcounteren);
  CHECK(scounteren);
  CHECK(mcountinhibit);
  CHECK(menvcfg);
  CHECK(senvcfg);
  CHECK(mstatus);
  CHECK(sstatus);
  CHECK(mepc);
  CHECK(sepc);
  CHECK(mtval);
  CHECK(stval);
  CHECK(mtvec);
  CHECK(stvec);
  CHECK(mcause);
  CHECK(scause);
  CHECK(satp);
  CHECK(mip);
  CHECK(mie);
  CHECK(mscratch);
  CHECK(sscratch);
  CHECK(mideleg);
  CHECK(medeleg);
  CHECK(fcsr);
#undef CHECK
}

} // namespace difftest
