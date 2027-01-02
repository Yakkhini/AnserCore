// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module SoftBackendDpi #(
  parameter int PMP_ENTRIES,
  localparam int PMP_WORDS = PMP_ENTRIES + PMP_ENTRIES / 8
)(
  input clock, reset, enable,
  input [63:0] resetPC, pc, faultAddr,
  input [31:0] inst,
  input [7:0] fault,
  output logic [63:0] nextPC, mstatus, satp,
  output logic taken, flush, fencei, sleeping,
  output logic [7:0] privilege,
  output logic [64*PMP_WORDS-1:0] pmp
);
  import "DPI-C" function bit backend_tick();
  import "DPI-C" function void backend_step(
    input longint unsigned pc, input int unsigned inst,
    input byte unsigned fault, input longint unsigned fault_addr,
    output longint unsigned next_pc, branch_target,
    output bit taken, retired, flush, fencei, mmio);
  import "DPI-C" function void backend_read_mmu(
    output byte unsigned privilege, output longint unsigned mstatus, satp,
    output longint unsigned pmp[PMP_WORDS]);

  always @(posedge clock) begin
    longint unsigned npc, target, status, translation, words[PMP_WORDS];
    byte unsigned priv;
    bit branch, retired, refetch, invalidate, mmio;
    if (reset) begin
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
    // End the device cycle even if the frontend stalled or WFI held the hart.
    if (reset)
      sleeping <= 0;
    else
      sleeping <= backend_tick();
    if (reset || enable) begin
      backend_read_mmu(priv, status, translation, words);
      privilege <= priv;
      mstatus <= status;
      satp <= translation;
      for (int i = 0; i < PMP_WORDS; i++)
        pmp[64*i +: 64] <= words[i];
    end
  end
endmodule
