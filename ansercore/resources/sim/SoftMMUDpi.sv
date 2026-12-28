// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module SoftMMUDpi(
  input clock, reset, valid, mprv, sum, mxr,
  input [7:0] privilege, mpp,
  input [63:0] satp, vaddr, pmpAddr, pmaAddr,
  input [1151:0] pmp,
  output logic [63:0] paddr,
  output logic pageFault, accessFault, allowFetch,
  output logic [4:0] pma
);
  import "DPI-C" function void mmu_req(
    input byte unsigned privilege, mpp, mprv, sum, mxr, kind,
    input longint unsigned satp, va, cfg0, cfg2, a0, a1, a2, a3, a4, a5, a6, a7,
                           a8, a9, a10, a11, a12, a13, a14, a15,
    output byte unsigned pf, af, output longint unsigned pa);
  import "DPI-C" function byte unsigned pmp_req(
    input byte unsigned privilege, mpp, mprv, length, kind,
    input longint unsigned pa, cfg0, cfg2, a0, a1, a2, a3, a4, a5, a6, a7,
                           a8, a9, a10, a11, a12, a13, a14, a15);
  import "DPI-C" function void pma_req(
    input longint unsigned pa, input byte unsigned length,
    output byte unsigned fetch, load, store, cacheable, memory);

  localparam byte unsigned FETCH = 0, HALFWORD = 2;
  wire [17:0][63:0] r = pmp; // pmpcfg0, pmpcfg2, pmpaddr0..15
  always @(posedge clock) begin
    byte unsigned pf, af;
    longint unsigned pa;
    if (reset) begin
      paddr <= 0;
      pageFault <= 0;
      accessFault <= 0;
    end else if (valid) begin
      mmu_req(privilege, mpp, 8'(mprv), 8'(sum), 8'(mxr), FETCH, satp, vaddr,
              r[0], r[1], r[2], r[3], r[4], r[5], r[6], r[7], r[8],
              r[9], r[10], r[11], r[12], r[13], r[14], r[15], r[16], r[17], pf, af, pa);
      paddr <= pa;
      pageFault <= pf[0];
      accessFault <= af[0];
    end
  end

  always_comb begin
    byte unsigned fetch, load, store, cacheable, memory;
    allowFetch = 1'(pmp_req(privilege, mpp, 8'(mprv), HALFWORD, FETCH, pmpAddr,
                            r[0], r[1], r[2], r[3], r[4], r[5], r[6], r[7], r[8],
                            r[9], r[10], r[11], r[12], r[13], r[14], r[15], r[16], r[17]));
    pma_req(pmaAddr, HALFWORD, fetch, load, store, cacheable, memory);
    pma = {memory[0], cacheable[0], store[0], load[0], fetch[0]};
  end
endmodule
