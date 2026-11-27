/* Issue 域公用小工具。 */
package ansercore.backend.issue

import chisel3._
import chisel3.util._

import ansercore.backend.Bundles._
import ansercore.backend.rename.AnsRenameRedirect

object AnsIssueUtils {

  /** ROB 是 128 项、robIdx 8 bit，模距离 < 128 即为更年轻，无需额外 flag。 */
  def isYounger(robIdx: UInt, redirectRobIdx: UInt): Bool = {
    val diff = robIdx -% redirectRobIdx
    diff =/= 0.U && !diff(diff.getWidth - 1)
  }

  def needFlush(robIdx: UInt, redirect: Valid[AnsRenameRedirect]): Bool = {
    val younger = isYounger(robIdx, redirect.bits.robIdx)
    val itself  = redirect.bits.flushItself && robIdx === redirect.bits.robIdx
    redirect.valid && (younger || itself)
  }

  /** 按经过的周期推进依赖年龄，每个周期边界恰好移位一次；消费者留在 IQ 等待时也要老化。 两位依赖的 01 -> 10 -> 00 由时间推进，不由 first/second 取消信号驱动。 发射元数据已提前对齐下一拍
    * data0，deqDly 保存时不能重复移位。 标记移出窗口只表示退出这套短期取消跟踪，不表示结果已经写回 PRF。
    */
  def shiftLoadDependency(dep: Vec[UInt]): Vec[UInt] =
    VecInit(dep.map(x => (x << 1)(x.getWidth - 1, 0)))

  /** 接收唤醒后下一拍的依赖：load 建立自己的根，其余生产者传播已有依赖。 */
  def wakeupDependency(dep: Vec[UInt], loadLane: Option[Int]): Vec[UInt] =
    VecInit(dep.zipWithIndex.map { case (bits, lane) =>
      if (loadLane.contains(lane)) 1.U(bits.getWidth.W)
      else (bits << 1)(bits.getWidth - 1, 0)
    })

  def mergeLoadDependency(deps: Seq[Vec[UInt]]): Vec[UInt] = {
    val width = deps.head.length
    VecInit((0 until width).map { i =>
      deps.map(_(i)).reduce(_ | _)
    })
  }

  def isLoadCancelled(deps: Vec[UInt], ldCancel: Vec[LoadCancel]): Bool =
    LoadShouldCancel(deps, ldCancel)
}
