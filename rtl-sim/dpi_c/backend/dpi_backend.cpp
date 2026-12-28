/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <autoconf.h>

#ifdef CONFIG_SOFT_BACKEND

#include "dpi_c/context.hpp"
#include "model/models.hpp"

#include <stdexcept>
#include <string>

namespace {
// FrontendExcept encoding, independent of the C++ enum values.
MMUFault decode_fault(unsigned char raw) {
  switch (raw) {
  case 0:
    return MMUFault::NONE;
  case 1:
    return MMUFault::PAGE;
  case 2:
    return MMUFault::ACCESS;
  default:
    throw std::invalid_argument("invalid fetch fault: " + std::to_string(raw));
  }
}
} // namespace

extern "C" void backend_reset(DpiLong reset_pc) {
  DPIContext::invoke(
      __func__, [&](DPIContext &dpi) { dpi.models.backend.reset(reset_pc); });
}

// Call once per accepted instruction. Both addresses are byte addresses;
// on a fetch fault, fault_addr identifies the faulting halfword.
extern "C" void backend_step(DpiLong pc, unsigned int inst,
                             unsigned char fetch_fault, DpiLong fault_addr,
                             DpiLong *next_pc, DpiLong *branch_target,
                             unsigned char *taken, unsigned char *retired,
                             unsigned char *flush, unsigned char *fencei,
                             unsigned char *mmio) {
  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    return dpi.models.backend.step(
        {pc, inst, decode_fault(fetch_fault), fault_addr});
  });
  *next_pc = result.next_pc;
  *branch_target = result.branch_target;
  *taken = result.taken;
  *retired = result.retired;
  *flush = result.flush;
  *fencei = result.fencei;
  *mmio = result.mmio;
}

// Fixed-size unpacked arrays in mmu_req order: pmpcfg0, pmpcfg2 and
// pmpaddr0..15.
extern "C" void backend_mmu_control(unsigned char *privilege, DpiLong *mstatus,
                                    DpiLong *satp, DpiLong pmpcfg[2],
                                    DpiLong pmpaddr[16]) {
  static_assert(MMUParams::PMP_ENTRIES <= 16,
                "MMU DPI supplies only pmpaddr0 through pmpaddr15");
  auto control = DPIContext::invoke(__func__, [](DPIContext &dpi) {
    return dpi.models.backend.mmu_control();
  });
  *privilege = static_cast<unsigned char>(control.privilege);
  *mstatus = control.mstatus;
  *satp = control.satp;
  for (unsigned i = 0; i < 2; ++i)
    pmpcfg[i] = i < control.pmpcfg.size() ? control.pmpcfg[i] : 0;
  for (unsigned i = 0; i < 16; ++i)
    pmpaddr[i] = i < control.pmpaddr.size() ? control.pmpaddr[i] : 0;
}

#endif
