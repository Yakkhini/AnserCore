// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module SoftBackendDpi #(
  localparam int PMP_ENTRIES = 16,
  localparam int CFG_WORDS = PMP_ENTRIES / 8
)(
  input clock, reset, enable,
  input [63:0] resetPC, pc, faultAddr,
  input [31:0] inst,
  input [7:0] fault,
  output logic [63:0] nextPC, mstatus, satp,
  output logic taken, flush, fencei,
  output logic [7:0] privilege,
  output logic [64*(CFG_WORDS+PMP_ENTRIES)-1:0] pmp
);
  import "DPI-C" function void backend_reset(input longint unsigned reset_pc);
  import "DPI-C" function void backend_step(
    input longint unsigned pc, input int unsigned inst,
    input byte unsigned fault, input longint unsigned fault_addr,
    output longint unsigned next_pc, branch_target,
    output bit taken, retired, flush, fencei, mmio);
  import "DPI-C" function void backend_mmu_control(
    output byte unsigned privilege, output longint unsigned mstatus, satp,
    output longint unsigned pmpcfg[CFG_WORDS], pmpaddr[PMP_ENTRIES]);

  always @(posedge clock) begin
    longint unsigned npc, target, status, translation, cfg[CFG_WORDS], addr[PMP_ENTRIES];
    byte unsigned priv;
    bit branch, retired, refetch, invalidate, mmio;
    if (reset) begin
      backend_reset(resetPC);
      nextPC <= resetPC;
      taken <= 0;
      flush <= 0;
      fencei <= 0;
    end else if (enable) begin
      backend_step(pc, inst, fault, faultAddr, npc, target, branch, retired, refetch, invalidate, mmio);
      nextPC <= npc;
      taken <= branch;
      flush <= refetch;
      fencei <= invalidate;
    end
    if (reset || enable) begin
      backend_mmu_control(priv, status, translation, cfg, addr);
      privilege <= priv;
      mstatus <= status;
      satp <= translation;
      for (int i = 0; i < CFG_WORDS; i++)
        pmp[64*i +: 64] <= cfg[i];
      for (int i = 0; i < PMP_ENTRIES; i++)
        pmp[64*(CFG_WORDS+i) +: 64] <= addr[i];
    end
  end
endmodule
