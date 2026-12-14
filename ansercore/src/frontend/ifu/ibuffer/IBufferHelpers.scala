// SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
//
// SPDX-License-Identifier: MulanPSL-2.0

package ansercore.frontend.ifu.ibuffer

import chisel3._
import utils.{Mux1H, Rota}

trait IBufferHelper extends HasIBufferParameters {

  def readWindow[T <: Data](entries: Vec[T], bankOH: UInt, rowOH: UInt): Vec[T] = {
    val rows       = VecInit(entries.grouped(NumReadBanks).map(row => VecInit(row)).toSeq)
    val currentRow = Mux1H(rowOH, rows)
    val nextRow    = Mux1H(rowOH, Rota(rows, 1, Rota.Left))
    VecInit((0 until NumReadBanks).map { pos =>
      Mux1H(bankOH, currentRow.toSeq.drop(pos) ++ nextRow.toSeq.take(pos))
    })
  }

}
