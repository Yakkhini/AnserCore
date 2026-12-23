// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.mem

import chisel3._

/** Handle Load Instruction
  *
  * Generate address by input operands, translate virtual address to physical address, and access memory to get data.
  *
  * ==Submodules==
  *
  * In Load Unit every stage in pipeline wrapped into a independent submodule for better verification and debugging.
  *
  *   - [[LoadUnitS0]]: Generate address then send request to MMU L1 TLB and VIPT DCache
  *   - [[LoadUnitS1]]: Get physical address from TLB response and send to DCache
  *   - [[LoadUnitS2]]: Get data from DCache response then send to backend module
  *
  * ==Interface==
  *
  * ==Transactions==
  *
  * ==Pipeline Design==
  *
  * ==State Machine==
  */
class LoadUnit extends MemModule {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  val s0 = Module(new LoadUnitS0)
  val s1 = Module(new LoadUnitS1)
  val s2 = Module(new LoadUnitS2)

  io.out := io.in + 1.U
}

class LoadUnitS0 extends MemModule {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  io.out := io.in + 1.U
}

class LoadUnitS1 extends MemModule {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  io.out := io.in + 1.U
}

class LoadUnitS2 extends MemModule {
  val io = IO(new Bundle {
    val in  = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  io.out := io.in + 1.U
}
