/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2
import chisel3._

/** Normalized obligations of one internal cache transaction. */
class CompactChiTransactionClass extends Bundle {
  val isRequest             = Bool()
  val isSnoop               = Bool()
  val isCmo                 = Bool()
  val isRead                = Bool()
  val isStash               = Bool()
  val needsDownstreamTxReq  = Bool()
  val needsDownstreamData   = Bool()
  val needsUpstreamCompData = Bool()
  val needsUpstreamCompAck  = Bool()
  val needsVictimReq        = Bool()
}

/** Classifies transaction obligations at the Compact CHI/cache boundary. */
object CompactChiTransaction {

  /** A permission-only ReadUnique may use only the requester's still-valid copy. */
  def readUniqueWithoutData(task: TaskBundle, dir: DirResult, p: CacheParams): Bool =
    task.channel === TaskChannel.Req && task.opcode === InternalOpcode.ReadUnique &&
      !task.expCompData && !task.denied && !dir.error && !dir.meta.tagErr &&
      dir.hit && dir.meta.client && dir.meta.clientState =/= 0.U &&
      dir.meta.clientID === task.srcID && Alias.equal(dir.meta.alias, task.alias, p)

  def classify(task: TaskBundle, dir: DirResult): CompactChiTransactionClass = {
    val result = Wire(new CompactChiTransactionClass)
    result := 0.U.asTypeOf(new CompactChiTransactionClass)
    val isSnoop      = task.channel === TaskChannel.Snp
    val isCmo        = InternalOpcode.isCmo(task.opcode)
    val isRead       = InternalOpcode.isRead(task.opcode)
    val isStash      = InternalOpcode.isStash(task.opcode)
    val isMakeUnique = task.opcode === InternalOpcode.MakeUnique
    val needsTxReq   = !task.cmoAll &&
      (!isSnoop && (!dir.hit ||
        ((task.opcode === InternalOpcode.ReadUnique || isMakeUnique) &&
          dir.meta.state === CacheState.SC)) || isCmo)
    val needsData    = !isSnoop && !isCmo && !isMakeUnique

    result.isRequest             := task.channel === TaskChannel.Req
    result.isSnoop               := isSnoop
    result.isCmo                 := isCmo
    result.isRead                := isRead
    result.isStash               := isStash
    result.needsDownstreamTxReq  := needsTxReq
    result.needsDownstreamData   := needsData
    result.needsUpstreamCompData := needsData && isRead
    result.needsUpstreamCompAck  := InternalOpcode.needsCompAck(task.opcode)
    result.needsVictimReq        := task.sendVictimReq || task.sendVictimData
    result
  }
}
