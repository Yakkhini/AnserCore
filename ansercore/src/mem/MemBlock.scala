// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._

/** Handle memory operations in CPU.
  *
  * Modern processor often using intruction supplyment, Out-of-Order dispatching and real executions. In backend view it
  * sometimes looks like a execution unit, just like ALU, FPU, etc. Originally it often has a Load Store Unit (LSU) in
  * some simple CPU design, but in high-performance design the memory access operations need to support more complex
  * functionality and becomes a critical bottleneck when considering the performance. So it eventually becomes a
  * serarate module alongside the frontend and backend modules.
  *
  * MemBlock will be instantiated in the top-level module of the CPU, and it will be connected to the backend module. It
  * handles Load Intruction and Store Instruction independently.
  *
  * ==Submodules==
  *
  *   - [[LoadUnit]]: 3 Cycles to handle load instruction
  *   - Store Unit: 3 Cycles to handle store instruction
  *
  * ==Interface==
  *
  * ==Transactions==
  *
  * ==Pipeline Design==
  *
  * ==State Machine==
  */
class MemBlock extends MemModule {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  io.out := io.in + 1.U
}
