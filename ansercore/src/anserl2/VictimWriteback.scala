/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2

import chisel3._

/** Classification of an already scheduled E.b Victim request. The MSHR still decides whether the Victim transaction is
  * needed.
  *
  * WriteCleanFull, WriteBackFull, Evict, and WriteEvictOrEvict here belong to the unchanged downstream E.b interface.
  * Use the reserved metadata, never a subsequent Directory hit or the incoming request's address. MakeInvalid's
  * discard/no-dirty-writeback gating stays in MSHRCtl.
  *
  * These four are the complete generated set. An LLC absorbs writes and holds whole lines, so WriteEvictFull,
  * WriteUnique*, WriteBackPtl and SnpRespDataPtl have no producer here; CoupledL2's own release path also hard-codes
  * `isWriteEvictFull = false.B`. CleanUnique, ReadClean and ReadShared are likewise unnecessary on the shared-read
  * path, which uses ReadNotSharedDirty or ReadUnique.
  */
object VictimWriteback {
  def opcode(state: CacheState.Type, request: UInt): UInt = {
    val dirty = state === CacheState.UD
    Mux(
      dirty,
      Mux(request === InternalOpcode.CleanShared, DownstreamOpcode.WriteCleanFull, DownstreamOpcode.WriteBackFull),
      Mux(InternalOpcode.isCmo(request), DownstreamOpcode.Evict, DownstreamOpcode.WriteEvictOrEvict),
    )
  }
}
