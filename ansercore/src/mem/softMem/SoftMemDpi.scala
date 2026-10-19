// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem.softMem

import chisel3._

/** All lanes and side effects advance together, exactly once per rising edge. */
private[softMem] class SoftMemDpi(layout: SoftMemDpiLayout, instance: Int) extends ExtModule {
  require(instance >= 0)
  override def desiredName = s"SoftMemDpi_$instance"
  val clk                  = IO(Input(Clock()))
  val rst                  = IO(Input(Bool()))
  val inputs               = IO(Input(UInt(layout.inBits.W)))
  val outputs              = IO(Output(UInt(layout.outBits.W)))
  setInline(
    s"$desiredName.sv",
    s"""
       |module $desiredName (
       |  input logic clk, input logic rst,
       |  input logic [${layout.inBits - 1}:0] inputs,
       |  output logic [${layout.outBits - 1}:0] outputs
       |);
       |  import "DPI-C" function void anser_softmem_step(
       |    input int unsigned instance_id, input int unsigned layout_crc,
       |    input bit reset, input bit [${layout.inBits - 1}:0] payload,
       |    output bit [${layout.outBits - 1}:0] response
       |  );
       |  bit [${layout.outBits - 1}:0] response;
       |  always @(posedge clk) begin
       |    anser_softmem_step($instance, 32'd${layout.checksum}, rst, inputs, response);
       |    outputs <= response;
       |  end
       |endmodule
       |""".stripMargin,
  )
}
