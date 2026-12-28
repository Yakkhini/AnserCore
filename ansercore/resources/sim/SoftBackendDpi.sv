// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module SoftBackendDpi(
  input clock, reset, enable,
  input [63:0] resetPC, pc, faultAddr,
  input [31:0] inst,
  input [7:0] fault,
  output logic [63:0] nextPC, mstatus, satp,
  output logic taken, flush, fencei, sleeping,
  output logic [7:0] privilege,
  output logic [1151:0] pmp
);
  import "DPI-C" function void backend_reset(input longint unsigned reset_pc);
  import "DPI-C" function bit backend_step(
    input longint unsigned pc, input int unsigned inst,
    input byte unsigned fault, input longint unsigned fault_addr,
    output longint unsigned next_pc,
    output bit taken, flush, fencei, sleeping);
  import "DPI-C" function bit backend_tick_wfi();
  import "DPI-C" function void backend_mmu_control(
    output byte unsigned privilege, output longint unsigned mstatus, satp,
    output longint unsigned pmpcfg[2], pmpaddr[16]);

  always @(posedge clock) begin
    longint unsigned npc, status, translation, cfg[2], addr[16];
    byte unsigned priv;
    bit branch, refetch, invalidate, sleep, refresh_mmu;
    refresh_mmu = reset;
    if (reset) begin
      backend_reset(resetPC);
      nextPC <= resetPC;
      taken <= 0;
      flush <= 0;
      fencei <= 0;
      sleeping <= 0;
    end else if (sleeping) begin
      sleeping <= backend_tick_wfi();
    end else if (enable) begin
      refresh_mmu = backend_step(pc, inst, fault, faultAddr, npc, branch,
                                 refetch, invalidate, sleep);
      nextPC <= npc;
      taken <= branch;
      flush <= refetch;
      fencei <= invalidate;
      sleeping <= sleep;
    end
    if (refresh_mmu) begin
      backend_mmu_control(priv, status, translation, cfg, addr);
      privilege <= priv;
      mstatus <= status;
      satp <= translation;
      for (int i = 0; i < 2; i++)
        pmp[64*i +: 64] <= cfg[i];
      for (int i = 0; i < 16; i++)
        pmp[128+64*i +: 64] <= addr[i];
    end
  end
endmodule
