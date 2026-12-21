// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.cache.dcache

import chisel3._
import chisel3.util._

trait DCacheHelpers extends HasDCacheParameters {
  def lineAddr(paddr: UInt): UInt =
    Cat(paddr(PAddrBits - 1, BlockOffsetBits), 0.U(BlockOffsetBits.W))

  def hasWritePermission(coh: UInt): Bool =
    coh === MetaState.UC || coh === MetaState.UD

  // Extract the bank index: addr(5, 3), three bits in the current configuration.
  def getBankIndex(addr: UInt): UInt = {
    require(addr.getWidth >= BankOffsetBits + BankBits)
    addr(BankOffsetBits + BankBits - 1, BankOffsetBits)
  }

  // Extract the cache set index.
  // The index occupies SetBits bits immediately above the bank field.
  // With the current geometry, this selects addr(13, 6), an eight-bit index.
  def getSetIndex(addr: UInt): UInt = {
    require(addr.getWidth >= UntagBits)
    addr(UntagBits - 1, BlockOffsetBits)
  }

  // Extract TagAlias from the virtual address using the line size, set count and page offset.
  // This selects vaddr[13:12] here, or zero if the entire index fits in the page offset.
  def getTagAlias(vaddr: UInt): UInt = {
    if (TagAliasBits == 0) {
      0.U(chi.tagAliasBits.W)
    } else {
      require(vaddr.getWidth >= PageOffsetBits + TagAliasBits)
      vaddr(PageOffsetBits + TagAliasBits - 1, PageOffsetBits)
    }
  }

  // Keep every physical bit above the in-page index, including bits overlapped by virtual aliases.
  def getPhysicalTag(addr: UInt): UInt = {
    require(addr.getWidth >= PAddrBits)
    addr(PAddrBits - 1, PhysicalTagOffset)
  }

  // Only SNP omits the low address bits. Compact-CHI REQ and EVT carry full byte addresses.
  def chiSnoopAddr(byteAddr: UInt): UInt = {
    require(byteAddr.getWidth >= PAddrBits)
    byteAddr(PAddrBits - 1, SnoopOffsetBits)
  }

  def chiByteAddr(snoopAddr: UInt): UInt = {
    require(snoopAddr.getWidth >= chi.snoopAddrBits)
    Cat(snoopAddr(chi.snoopAddrBits - 1, 0), 0.U(SnoopOffsetBits.W))
  }

  // Reconstruct the set from physical index bits within the page and alias bits above the page offset.
  // The result is SetBits wide, currently {tagAlias, addr[11:6]}.
  def dcacheSet(tagAlias: UInt, byteAddr: UInt): UInt = {
    val aliasBits  = TagAliasBits
    val inPageBits = PageOffsetBits - BlockOffsetBits
    require(chi.tagAliasBits == aliasBits)
    require(byteAddr.getWidth >= UntagBits)
    if (aliasBits == 0) {
      byteAddr(UntagBits - 1, BlockOffsetBits)
    } else {
      require(tagAlias.getWidth >= aliasBits && inPageBits >= 0)
      if (inPageBits == 0) tagAlias(aliasBits - 1, 0)
      else Cat(tagAlias(aliasBits - 1, 0), byteAddr(PageOffsetBits - 1, BlockOffsetBits))
    }
  }

  // Reconstruct only the low virtual address bits needed for set lookup: {zeros, tagAlias, page offset}.
  def vaddrFromAlias(tagAlias: UInt, byteAddr: UInt): UInt = {
    require(byteAddr.getWidth >= PageOffsetBits)
    val page = byteAddr(PageOffsetBits - 1, 0)
    if (TagAliasBits == 0) {
      Cat(0.U((VAddrBits - PageOffsetBits).W), page)
    } else {
      val high = VAddrBits - PageOffsetBits - TagAliasBits
      require(tagAlias.getWidth >= TagAliasBits && high >= 0)
      if (high == 0) Cat(tagAlias(TagAliasBits - 1, 0), page)
      else Cat(0.U(high.W), tagAlias(TagAliasBits - 1, 0), page)
    }
  }

  def getDirectMapWay(addr: UInt): UInt =
    addr(DirectMapWayOffset + WayBits - 1, DirectMapWayOffset)

  // Use a balanced reduction tree to shorten the critical path.
  object ParallelOperation {
    def apply[T](xs: Seq[T], func: (T, T) => T): T = {
      require(xs.nonEmpty)
      xs match {
        case Seq(a)    => a
        case Seq(a, b) => func(a, b)
        case _         =>
          apply(Seq(apply(xs.take(xs.size / 2), func), apply(xs.drop(xs.size / 2), func)), func)
      }
    }
  }

  object ParallelMux {
    def apply[T <: Data](in: Seq[(Bool, T)]): T         = {
      val xs = in.map { case (cond, x) => Mux(cond, x, 0.U.asTypeOf(x)) }
      ParallelOR(xs)
    }
    def apply[T <: Data](sel: Seq[Bool], in: Seq[T]): T = apply(sel.zip(in))
  }

  object ParallelPriorityMux {
    def apply[T <: Data](in: Seq[(Bool, T)]): T         =
      ParallelOperation(in, (a: (Bool, T), b: (Bool, T)) => (a._1 || b._1, Mux(a._1, a._2, b._2)))._2
    def apply[T <: Data](sel: Bits, in:      Seq[T]): T = apply((0 until in.size).map(sel(_)), in)
    def apply[T <: Data](sel: Seq[Bool], in: Seq[T]): T = apply(sel.zip(in))
  }

  object ParallelOR {
    def apply[T <: Data](xs: Seq[T]): T =
      ParallelOperation(xs, (a: T, b: T) => (a.asUInt | b.asUInt).asTypeOf(xs.head))
  }

  object ParallelORR {
    def apply(in: Seq[Bool]): Bool = ParallelOR(in)
    def apply(in: Bits): Bool      = apply(in.asBools)
  }

}
