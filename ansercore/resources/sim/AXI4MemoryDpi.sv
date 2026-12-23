// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

module AXI4MemoryDpi #(
  parameter int DATA_BITS = 64
)(
  input clock, reset,
  input readReqValid,
  input [63:0] readReqOffset,
  input [31:0] readReqId,
  output logic readReqAccept,
  input writeReqValid,
  input [63:0] writeReqOffset,
  input [31:0] writeReqId,
  output logic writeReqAccept,
  input readRespEnable, readRespTake,
  output logic readRespValid,
  output logic [31:0] readRespId,
  input readEn,
  input [63:0] readOffset,
  output logic [DATA_BITS-1:0] readData,
  input writeEn,
  input [63:0] writeOffset,
  input [DATA_BITS-1:0] writeData,
  input [DATA_BITS/8-1:0] writeStrb
);
  localparam int WORDS = DATA_BITS / 64;

  import "DPI-C" function void dram_tick();
  import "DPI-C" function byte unsigned memory_request(
    input longint unsigned offset, input int unsigned id, input byte unsigned is_write);
  import "DPI-C" function longint unsigned memory_response(input byte unsigned is_write);
  import "DPI-C" function longint unsigned memory_read(input longint unsigned offset);
  import "DPI-C" function void memory_write(
    input longint unsigned offset, input longint unsigned data, input byte unsigned strobe);

  // Advance DRAM exactly once per active edge, before processing requests and responses.
  always @(posedge clock) begin
    if (reset) begin
      readReqAccept <= 1'b0;
      writeReqAccept <= 1'b0;
      readRespValid <= 1'b0;
      readRespId <= 32'h0;
      readData <= '0;
    end else begin
      dram_tick();

      // Retry rejected requests, but do not resubmit an accepted request held valid.
      if (readReqValid && !readReqAccept)
        readReqAccept <= memory_request(readReqOffset, readReqId, 8'd0) != 8'd0;
      else if (!readReqValid)
        readReqAccept <= 1'b0;

      if (writeReqValid && !writeReqAccept)
        writeReqAccept <= memory_request(writeReqOffset, writeReqId, 8'd1) != 8'd0;
      else if (!writeReqValid)
        writeReqAccept <= 1'b0;

      if (readRespValid) begin
        if (readRespTake)
          readRespValid <= 1'b0;
      end else if (readRespEnable) begin
        longint unsigned read_resp;
        read_resp = memory_response(8'd0);
        readRespValid <= read_resp[32];
        readRespId <= read_resp[31:0];
      end

      // AXI sends B when the bytes are written. Drain the timing response separately.
      void'(memory_response(8'd1));

      // Transfer each beat as consecutive 8-byte lanes on the same edge.
      if (readEn) begin
        for (int word = 0; word < WORDS; ++word)
          readData[word*64 +: 64] <= memory_read(readOffset + word*8);
      end
      if (writeEn) begin
        for (int word = 0; word < WORDS; ++word)
          memory_write(writeOffset + word*8, writeData[word*64 +: 64], writeStrb[word*8 +: 8]);
      end
    end
  end
endmodule
