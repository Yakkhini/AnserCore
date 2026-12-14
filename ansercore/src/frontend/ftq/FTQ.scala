// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ftq

import chisel3._
import chisel3.util._
import utils.HasCircularQueuePtrHelper
import ansercore.frontend.FTQToBPUIO
import ansercore.frontend.BPUToFTQIO
import ansercore.frontend.IFUToFTQIO
import ansercore.frontend.FTQToIFUIO
import ansercore.BackendFetchAction
import ansercore.frontend.{CFIAttribute, CFIType, FetchBlock, FetchBlockEnd, RASAction}
import ansercore.frontend.BackendFTQIO
import ansercore.frontend.bpu.BPURedirectAction

class FTQ extends FTQModule with HasCircularQueuePtrHelper with FTQHelper {
  class FTQIO extends FTQBundle {
//ftq <=> bpu
    val fromBPU = Flipped(new BPUToFTQIO)
    val toBPU   = new FTQToBPUIO
// ftq <=> ifu
    val fromIFU = Flipped(new IFUToFTQIO)
    val toIFU   = new FTQToIFUIO
// ftq <=> backend
    val backend = Flipped(new BackendFTQIO)
  }

  val io                   = IO(new FTQIO)
//---------------alias----------------------------//
  val fromBPU              = io.fromBPU
  val fromIFU              = io.fromIFU
  // BPU s1
  val s1FetchValid         = fromBPU.s1FetchStartPC.valid
  val s1Fire               = fromBPU.s1FetchStartPC.fire
  val s1FetchStartPC       = fromBPU.s1FetchStartPC.bits
  // BPU s3
  val s3Valid              = fromBPU.s3Update.valid
  val s3Update             = fromBPU.s3Update.bits
  val s3FTQPtr             = s3Update.ftqPtr
  // backend
  val backendCommitValid   = io.backend.commit.valid
  val backendCommit        = io.backend.commit.bits
  val backendRedirectValid = io.backend.redirect.valid
  val backendRedirect      = io.backend.redirect.bits
  val backendRedirectPtr   = backendRedirect.redirectPosition.ptr
  // predecode
  val predecodeValid       = fromIFU.predecodeUpdate.valid
  val predecodestartPC     = fromIFU.predecodeUpdate.bits.startPC
  val predecodeInfo        = fromIFU.predecodeUpdate.bits.preDecodeInfo
  val predecodeEnd         = predecodeInfo.end
  val predecodePtr         = fromIFU.predecodePtr

  // lookup
  val lookupFire             = io.toIFU.lookup.fire
  // fetch
  val fetchFire              = io.toIFU.fetch.fire
  // commit
  val popFire                = io.toBPU.train.fire
//---------------FIFO----------------------------//
  val pushPtr                = RegInit(0.U.asTypeOf(new FTQPtr))
  val lookupPtr              = RegInit(0.U.asTypeOf(new FTQPtr))
  val fetchPtr               = RegInit(0.U.asTypeOf(new FTQPtr))
  // Entries in [popPtr, commitPtr) have committed and are ready to train.
  val commitPtr              = RegInit(0.U.asTypeOf(new FTQPtr))
  val popPtr                 = RegInit(0.U.asTypeOf(new FTQPtr))
  val ftqEntries             = RegInit(VecInit.fill(FTQSize)(0.U.asTypeOf(new FTQEntry)))
  // Backend redirects take priority over predecode. An S3 override keeps its own block and flushes younger blocks.
  val bpuOverride            = s3Valid && s3Update.overridesPrevious
  val predecodeRedirectValid = predecodeValid && predecodeInfo.redirectValid
  val redirectFlush          = backendRedirectValid || predecodeRedirectValid
  val redirectPtr            = Mux(backendRedirectValid, backendRedirectPtr, predecodePtr)
  val afterS3                = s3FTQPtr + 1.U
  val redirectEntry          = ftqEntries(redirectPtr.value)
  val backendEntry           = ftqEntries(backendRedirectPtr.value)
  val backendOffset          = backendRedirect.redirectPosition.offset
  val backendIsRVC           = backendEntry.isRVC(backendOffset)
  val replay                 = backendRedirectValid && backendRedirect.fetchAction === BackendFetchAction.replayInst
  val replayLength           = Mux(backendIsRVC, 1.U, 2.U)
  // A replay retains only the prefix preceding the replayed instruction.
  val isFirstInstInBlock     = (backendOffset === 0.U) || ((backendOffset === 1.U) && !backendIsRVC)
  val discardRedirectEntry   = replay && isFirstInstInBlock
  val afterRedirect          = Mux(discardRedirectEntry, redirectPtr, redirectPtr + 1.U)

  val lookupOverrideFlush = bpuOverride && (lookupPtr > s3FTQPtr)
  val fetchOverrideFlush  = bpuOverride && (fetchPtr > s3FTQPtr)

  when(redirectFlush) {
    pushPtr := afterRedirect
  }.elsewhen(bpuOverride) {
    pushPtr := afterS3
  }.elsewhen(s1Fire) {
    pushPtr := pushPtr + 1.U
  }

  when(redirectFlush) {
    lookupPtr := afterRedirect
  }.elsewhen(lookupOverrideFlush) {
    lookupPtr := afterS3
  }.elsewhen(lookupFire) {
    lookupPtr := lookupPtr + 1.U
  }

  when(redirectFlush) {
    fetchPtr := afterRedirect
  }.elsewhen(fetchOverrideFlush) {
    fetchPtr := afterS3
  }.elsewhen(fetchFire) {
    fetchPtr := fetchPtr + 1.U
  }

  when(popFire) {
    popPtr := popPtr + 1.U
  }

  val backendEndOffset = Mux(replay && !discardRedirectEntry, backendOffset - replayLength, backendOffset)
  when(backendCommitValid && backendRedirectValid && backendCommit.ptr === backendRedirectPtr) {
    assert(
      backendCommit.offset =/= backendOffset,
      "Backend cannot commit and redirect the same instruction in one cycle",
    )
  }

  val commitAtBlockEnd = backendCommit.offset === ftqEntries(backendCommit.ptr.value).fetchBlock.end.endOffset
  when(backendCommitValid) {
    commitPtr := Mux(commitAtBlockEnd, backendCommit.ptr + 1.U, backendCommit.ptr)
  }

  val backendRedirectAtBlockEnd  = backendOffset === backendEntry.fetchBlock.end.endOffset
  val conditionalBranchAttribute = Wire(new CFIAttribute)
  conditionalBranchAttribute.cfiType   := CFIType.conditional
  conditionalBranchAttribute.rasAction := RASAction.none

  val backendRedirectEnd = Wire(new FetchBlockEnd)
  backendRedirectEnd.endOffset    := backendEndOffset
  backendRedirectEnd.taken        := backendRedirect.actualTaken
  backendRedirectEnd.target       := backendRedirect.target
  // Predecode has verified the old tail. An earlier mispredicted exit is a conditional branch.
  backendRedirectEnd.cfiAttribute := Mux(
    backendRedirect.mispredict,
    Mux(backendRedirectAtBlockEnd, backendEntry.fetchBlock.end.cfiAttribute, conditionalBranchAttribute),
    CFIAttribute.none,
  )

  ftqEntries.zipWithIndex.foreach { case (entry, idx) =>
    val pushEn = s1Fire && idx.U === pushPtr.value

    val predecodeEn   = predecodeValid && idx.U === predecodePtr.value
    val bpuS3UpdateEn = s3Valid && idx.U === s3FTQPtr.value
    // Predecode sees the instructions and takes priority for prediction fields. S3 still supplies the training metadata.
    val backendEn     = backendRedirectValid && idx.U === backendRedirectPtr.value

    when(pushEn) {
      entry.fetchBlock.startPC := s1FetchStartPC
    }

    when(backendEn) {
      entry.fetchBlock.end := backendRedirectEnd
    }.elsewhen(predecodeEn) {
      entry.fetchBlock.end := predecodeEnd
    }.elsewhen(bpuS3UpdateEn) {
      entry.fetchBlock.end := s3Update.end
    }

    when(pushEn) {
      entry.mispredict := false.B
    }.elsewhen(backendEn && backendRedirect.mispredict) {
      entry.mispredict := true.B
    }.elsewhen(predecodeEn && predecodeInfo.redirectValid) {
      entry.mispredict := true.B
    }

    when(predecodeEn) {
      entry.isRVC := predecodeInfo.isRVC
    }

    when(bpuS3UpdateEn) {
      entry.meta.ftbMeta.brSlot.offset  := s3Update.meta.ftb.brSlot.offset
      entry.meta.ftbMeta.brSlot.lower   := s3Update.meta.ftb.brSlot.lower
      entry.meta.ftbMeta.brSlot.tarStat := s3Update.meta.ftb.brSlot.tarStat
      entry.meta.tageMeta               := s3Update.meta.tage
      entry.meta.ittageMeta             := s3Update.meta.ittage
      entry.spec.rasCheckpoint          := s3Update.meta.ras
      entry.spec.phrCheckpoint          := s3Update.meta.phr
    }

    val predecodeFTBAlias = predecodeEn && predecodeInfo.ftbAlias
    val s3Slots           = s3Update.meta.ftb
    val predecodeTailSlot = predecodeInfo.decodeDirectTail
    val usePredecodeTail  = predecodeFTBAlias && predecodeTailSlot.valid
    when(bpuS3UpdateEn || predecodeFTBAlias) {
      entry.meta.ftbMeta.brSlot.valid          := Mux(predecodeFTBAlias, false.B, s3Slots.brSlot.valid)
      entry.meta.ftbMeta.tailSlot.cfiAttribute := Mux(
        predecodeFTBAlias,
        Mux(predecodeTailSlot.valid, predecodeTailSlot.bits.cfiAttribute, CFIAttribute.none),
        s3Slots.tailSlot.cfiAttribute,
      )
    }
    when(bpuS3UpdateEn || usePredecodeTail) {
      val tailWriteData = Mux(usePredecodeTail, predecodeTailSlot.bits, s3Slots.tailSlot)
      entry.meta.ftbMeta.tailSlot.offset  := tailWriteData.offset
      entry.meta.ftbMeta.tailSlot.lower   := tailWriteData.lower
      entry.meta.ftbMeta.tailSlot.tarStat := tailWriteData.tarStat
    }
  }

  // lookup
  val lookupBypass     = lookupPtr === pushPtr
  val lookupEntry      = ftqEntries(lookupPtr.value)
  val hasPendingLookup = pushPtr > lookupPtr
  // fetch
  val fetchBypass      = fetchPtr === lookupPtr
  val fetchEntry       = ftqEntries(fetchPtr.value)
  val fetchFromS1      = fetchBypass && lookupBypass
  val hasPendingFetch  = lookupPtr > fetchPtr

  // An S3 override does not redirect the BPU.
  val backendRedirectBlock = Wire(new FetchBlock)
  backendRedirectBlock.startPC := backendEntry.fetchBlock.startPC
  backendRedirectBlock.end     := backendRedirectEnd
  // A replay uses the original instruction offset even when the retained block was shortened.
  val backendRestartPC = utils.Mux1H(
    Seq(
      (backendRedirect.fetchAction === BackendFetchAction.replayInst) ->
        cfiPC(backendRedirectBlock.startPC, backendOffset, backendIsRVC),
      (backendRedirect.fetchAction === BackendFetchAction.nextInst)   -> backendRedirectBlock.fallThroughPC,
      (backendRedirect.fetchAction === BackendFetchAction.useTarget)  -> backendRedirectBlock.end.target,
    )
  )

  val predecodeRedirectBlock = Wire(new FetchBlock)
  predecodeRedirectBlock.startPC := predecodestartPC
  predecodeRedirectBlock.end     := predecodeEnd

  val redirectBlock = Mux(backendRedirectValid, backendRedirectBlock, predecodeRedirectBlock)

//to IFU
  val lookupReqAvailable = hasPendingLookup || (lookupBypass && s1Fire)
  io.toIFU.lookup.valid         := !(redirectFlush || lookupOverrideFlush) && lookupReqAvailable
  io.toIFU.lookup.bits.lookupPC := Mux(lookupBypass, s1FetchStartPC, lookupEntry.fetchBlock.startPC)
  io.toIFU.lookup.bits.ftqPtr   := lookupPtr

  io.toIFU.fetch.valid         := !(redirectFlush || fetchOverrideFlush) &&
    (hasPendingFetch || fetchBypass && lookupReqAvailable)
  io.toIFU.fetch.bits.ftqPtr   := fetchPtr
  io.toIFU.fetch.bits.startPC  := Mux(fetchFromS1, s1FetchStartPC, fetchEntry.fetchBlock.startPC)
  io.toIFU.fetch.bits.parallel := fetchBypass
  io.toIFU.bpuOverride.valid   := bpuOverride
  io.toIFU.bpuOverride.bits    := s3FTQPtr
//predecode
  // The earliest instruction response can coincide with the S3 write for this block.
  val predecodeEntry = ftqEntries(predecodePtr.value)
  val predecodeS3Hit = s3Valid && s3FTQPtr === predecodePtr
  io.toIFU.predecodeQueryResp.end      := Mux(predecodeS3Hit, s3Update.end, predecodeEntry.fetchBlock.end)
  io.toIFU.predecodeQueryResp.ftbSlots := Mux(predecodeS3Hit, s3Update.meta.ftb, predecodeEntry.meta.ftbMeta)

//to BPU
  val full = isFull(pushPtr, popPtr)
  io.fromBPU.s1FetchStartPC.ready := !full
  io.toBPU.bpuPtr                 := pushPtr
//train
  val trainValid = popPtr =/= commitPtr
  val trainEntry = ftqEntries(popPtr.value)
  io.toBPU.train.valid              := trainValid
  io.toBPU.train.bits.fetchBlock    := trainEntry.fetchBlock
  io.toBPU.train.bits.mispredict    := trainEntry.mispredict
  io.toBPU.train.bits.meta.ftb      := trainEntry.meta.ftbMeta
  io.toBPU.train.bits.meta.tage     := trainEntry.meta.tageMeta
  io.toBPU.train.bits.meta.ittage   := trainEntry.meta.ittageMeta
  io.toBPU.train.bits.meta.phr      := trainEntry.spec.phrCheckpoint
//redirect
  io.toBPU.redirect.valid           := redirectFlush
  io.toBPU.redirect.bits.fetchBlock := redirectBlock
  io.toBPU.redirect.bits.restartPC  := Mux(backendRedirectValid, backendRestartPC, predecodeRedirectBlock.nextPC)
  io.toBPU.redirect.bits.action     := Mux(
    backendRedirectValid,
    Mux(
      backendRedirect.fetchAction === BackendFetchAction.waitForResume,
      BPURedirectAction.waitForResume,
      BPURedirectAction.usePC,
    ),
    Mux(predecodeEnd.taken && predecodeEnd.cfiAttribute.hasPop, BPURedirectAction.useRAS, BPURedirectAction.usePC),
  )
  val useS3Checkpoint = !backendRedirectValid && predecodeRedirectValid && predecodeS3Hit
  io.toBPU.redirect.bits.checkpoint.phr := Mux(useS3Checkpoint, s3Update.meta.phr, redirectEntry.spec.phrCheckpoint)
  io.toBPU.redirect.bits.checkpoint.ras := Mux(useS3Checkpoint, s3Update.meta.ras, redirectEntry.spec.rasCheckpoint)

//to Backend
  for (port <- 0 until NumPredQueryPorts) {
    val queryPos    = io.backend.predQuery(port).req
    val queryEntry  = ftqEntries(queryPos.ptr.value)
    val queryEnd    = queryEntry.fetchBlock.end
    val queryOffset = queryPos.offset
    val queryRVC    = queryEntry.isRVC(queryOffset)
    io.backend.predQuery(port).resp.cfiPC  := cfiPC(queryEntry.fetchBlock.startPC, queryOffset, queryRVC)
    io.backend.predQuery(port).resp.taken  := queryEnd.taken && queryOffset === queryEnd.endOffset
    io.backend.predQuery(port).resp.target := queryEnd.target
  }
}
