/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

package anserl2.debug

import anserl2.CacheParams
import chisel3._

/** Same s3 decision boundary as XSCache's L2MP monitor, with native identities. */
class MainPipeEntry(p: CacheParams) extends Bundle {
  val slice       = UInt(p.sliceBits.W)
  val channel     = UInt(2.W)
  val opcode      = UInt(4.W)
  val srcID       = UInt(11.W)
  val txnID       = UInt(12.W)
  val tag         = UInt(p.tagBits.W)
  val set         = UInt(p.setBits.W)
  val tagAlias    = UInt(p.aliasWidth.W)
  val mshrTask    = Bool()
  val mshrId      = UInt(p.mshrBits.W)
  val dirHit      = Bool()
  val dirWay      = UInt(p.wayBits.W)
  val clientID    = UInt(11.W)
  val clientAlias = UInt(p.aliasWidth.W)
  val state       = UInt(2.W)
  val allocate    = Bool()
}
