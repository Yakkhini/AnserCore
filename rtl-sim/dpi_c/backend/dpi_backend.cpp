/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include <ansercore/autoconf.h>

#ifdef CONFIG_SOFT_BACKEND

#include "dpi_c/context.hpp"
#include "dpi_c/mmu/pmp.hpp"
#include "model/models.hpp"
#include "service/services.hpp"

#include <algorithm>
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

extern "C" unsigned char backend_tick() {
  return DPIContext::invoke(__func__, [](DPIContext &dpi) {
    dpi.models.backend.tick();
    return dpi.models.backend.sleeping();
  });
}

// Call once per accepted instruction. Both addresses are byte addresses;
// on a fetch fault, fault_addr identifies the faulting halfword.
extern "C" void backend_step(DpiLong pc, unsigned int inst,
                             unsigned char fetch_fault, DpiLong fault_addr,
                             DpiLong *next_pc, unsigned char *taken,
                             unsigned char *flush, unsigned char *fencei) {
  auto result = DPIContext::invoke(__func__, [&](DPIContext &dpi) {
    auto step = dpi.models.backend.step(
        {pc, inst, decode_fault(fetch_fault), fault_addr});
    if (step.retired)
      dpi.services.on_retire(pc);
    return step;
  });
  *next_pc = result.next_pc;
  *taken = result.taken;
  *flush = result.flush;
  *fencei = result.fencei;
}

extern "C" void backend_read_mmu(unsigned char *privilege, DpiLong *mstatus,
                                 DpiLong *satp, DpiLong *pmp) {
  auto control = DPIContext::invoke(__func__, [](DPIContext &dpi) {
    return dpi.models.backend.mmu_control();
  });
  *privilege = static_cast<unsigned char>(control.privilege);
  *mstatus = control.mstatus;
  *satp = control.satp;
  auto *addr = pmp + dpi::PMP_CFG_WORDS;
  auto cfg_end = std::copy(control.pmp.cfg.begin(), control.pmp.cfg.end(), pmp);
  auto addr_end =
      std::copy(control.pmp.addr.begin(), control.pmp.addr.end(), addr);
  std::fill(cfg_end, addr, 0);
  std::fill(addr_end, addr + dpi::PMP_ENTRIES, 0);
}

#endif
