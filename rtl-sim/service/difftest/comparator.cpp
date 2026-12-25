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
  if (slot)
    error << " slot=" << std::dec << *slot << std::hex;
  if (insn)
    error << " inst=0x" << *insn;
  error << ": " << name;
  if (index >= 0)
    error << std::dec << index;
  error << std::hex << " DUT=0x" << actual << " REF=0x" << expected;
  throw std::runtime_error(error.str());
}

void Comparator::compare_trap(const ArchEvent &event,
                              const ArchState &ref) const {
  if (ref.priv != 3 && ref.priv != 1)
    throw std::runtime_error("DiffTest: REF did not enter M or S mode");
  check("trap cause", event.cause, ref.priv == 3 ? ref.mcause : ref.scause);
  check("trap epc", event.exception_pc, ref.priv == 3 ? ref.mepc : ref.sepc);
}

void Comparator::compare_store(const StoreEvent &dut, const StoreEvent &ref) {
  uint64_t mask = 0;
  for (unsigned i = 0; i < 8; ++i)
    if (dut.mask & (1u << i))
      mask |= 0xffull << (i * 8);
  if (dut.addr == ref.addr && dut.mask == ref.mask &&
      ((dut.data ^ ref.data) & mask) == 0)
    return;
  std::ostringstream error;
  error << "DiffTest store mismatch (address/mask/data): " << std::hex
        << "DUT=0x" << dut.addr << "/" << unsigned(dut.mask) << "/" << dut.data
        << " REF=0x" << ref.addr << "/" << unsigned(ref.mask) << "/"
        << ref.data;
  throw std::runtime_error(error.str());
}

void Comparator::compare_state(const ArchState &actual,
                               const ArchState &expected) const {
  if (actual.pc)
    check("pc", *actual.pc, expected.pc.value());
  for (unsigned i = 0; i < actual.pmpcfg.size(); ++i)
    check("pmpcfg", actual.pmpcfg[i], expected.pmpcfg[i], 2 * i);
  for (unsigned i = 0; i < actual.pmpaddr.size(); ++i)
    check("pmpaddr", actual.pmpaddr[i], expected.pmpaddr[i], i);
  for (unsigned i = 0; i < 32; ++i) {
    check("x", actual.gpr[i], expected.gpr[i], i);
    check("f", actual.fpr[i], expected.fpr[i], i);
  }
#define CHECK(field) check(#field, actual.field, expected.field)
  CHECK(priv);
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
