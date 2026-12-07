/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.utils

import chisel3._
import chisel3.util.HasBlackBoxInline

/** Low-level latch gate; map EICG_wrapper to the target library's ICG cell. */
class ClockGate extends BlackBox with HasBlackBoxInline {
  override def desiredName: String = "EICG_wrapper"
  val io                           = IO(new Bundle {
    val in      = Input(Clock())
    val en      = Input(Bool())
    val test_en = Input(Bool())
    val out     = Output(Clock())
  })
  setInline(
    "EICG_wrapper.sv",
    """
module EICG_wrapper(input in, input en, input test_en, output out);
  reg enabled;
  always_latch begin
    if (!in) enabled = en | test_en;
  end
  assign out = in & enabled;
endmodule
""",
  )
}
