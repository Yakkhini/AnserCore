// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module SoftMMUDpi #(
  localparam int PMP_ENTRIES = 16,
  localparam int PMP_WORDS = PMP_ENTRIES + PMP_ENTRIES / 8
)(
  input clock, reset, valid, mprv, sum, mxr,
  input [7:0] privilege, mpp,
  input [63:0] satp, vaddr, pmpAddr, pmaAddr,
  input [64*PMP_WORDS-1:0] pmp,
  output logic [63:0] paddr,
  output logic pageFault, accessFault, allowFetch,
  output logic [4:0] pma
);
  import "DPI-C" function void mmu_req(
    input byte unsigned privilege, mpp, mprv, sum, mxr, kind,
    input longint unsigned satp, va, input longint unsigned pmp[PMP_WORDS],
    output byte unsigned pf, af, output longint unsigned pa);
  import "DPI-C" function byte unsigned pmp_req(
    input byte unsigned privilege, mpp, mprv, length, kind,
    input longint unsigned pa, input longint unsigned pmp[PMP_WORDS]);
  import "DPI-C" function void pma_req(
    input longint unsigned pa, input byte unsigned length,
    output byte unsigned fetch, load, store, cacheable, memory);

  localparam byte unsigned FETCH = 0, HALFWORD = 2;
  // Packed RV64 pmpcfg words first, then one address per entry.
  longint unsigned words[PMP_WORDS];
  for (genvar i = 0; i < PMP_WORDS; i++)
    assign words[i] = pmp[64*i +: 64];
  always @(posedge clock) begin
    byte unsigned pf, af;
    longint unsigned pa;
    if (reset) begin
      paddr <= 0;
      pageFault <= 0;
      accessFault <= 0;
    end else if (valid) begin
      mmu_req(privilege, mpp, 8'(mprv), 8'(sum), 8'(mxr), FETCH, satp, vaddr,
              words, pf, af, pa);
      paddr <= pa;
      pageFault <= pf[0];
      accessFault <= af[0];
    end
  end

  always_comb begin
    byte unsigned fetch, load, store, cacheable, memory;
    allowFetch = 1'(pmp_req(privilege, mpp, 8'(mprv), HALFWORD, FETCH, pmpAddr,
                            words));
    pma_req(pmaAddr, HALFWORD, fetch, load, store, cacheable, memory);
    pma = {memory[0], cacheable[0], store[0], load[0], fetch[0]};
  end
endmodule
