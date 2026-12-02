package libext.bitmap

import spinal.core.sim._
import scala.collection.mutable

/** BitMap SimEnv（test 侧）：驱动/监视/记分板骨架。
  * 采样范式沿用 §14.5（Task 0 实证 Icarus 同沿一致快照与 Verilator 相同）：
  * waitSampling 后读沿前快照，写入下一沿被 DUT 采样。
  * 断言用 check（先落盘再抛出）——scalatest 3.0.8 带 clue 的 assert 宏与 classpath scalactic 不兼容。 */
class BitMapSimEnv(config: BitMapConfig) extends BitMap(config) {
  // 需观察的内部信号（DUT 成员均 public，无需 main 侧放宽）
  ram0.mem.simPublic()
  if (config.dualRamEn) ram1.mem.simPublic()
  primary_bitmap.simPublic(); backup_bitmap.simPublic()
  primary_addr.simPublic(); backup_addr.simPublic(); bit_index.simPublic()
  scan_ptr.simPublic(); clr_pending.simPublic() // parked(DV)：clr_pending 峰值实测

  val sent     = mutable.ArrayBuffer[Int]() // 已发送完成指针
  val released = mutable.ArrayBuffer[Int]() // release 累计信用（每笔恒 W）
  val got      = mutable.ArrayBuffer[Int]() // avail 已输出指针（按序）

  /** 断言助手：失败先打印再抛出（避开 scalatest 带 clue assert 宏 NoSuchMethodError） */
  def check(cond: Boolean, msg: => String): Unit = {
    if (!cond) {
      println("[FAIL] " + msg)
      throw new AssertionError(msg)
    }
  }

  def init(): Unit = {
    io.cmpl.valid #= false
    io.avail.ready #= true
    if (config.dumpEn) io.dump.valid #= false
  }

  def waitInit(): Unit = {
    while (!io.init_done.toBoolean) clockDomain.waitSampling()
  }

  /** 发送一笔完成指针（Flow，无反压）：写入下一沿被采样，采样沿后拉低 valid */
  def sendCmpl(ptr: Int): Unit = {
    io.cmpl.payload #= ptr
    io.cmpl.valid #= true
    clockDomain.waitSampling()
    io.cmpl.valid #= false
    sent += ptr
  }

  /** avail 监视 + 按序记分板：fire=valid&&ready（Scala 层算，禁读 .fire 懒信号） */
  def availMon(expectOrder: Boolean = true): Unit = {
    var target = 0
    while (true) {
      clockDomain.waitSampling()
      val v = io.avail.valid.toBoolean; val r = io.avail.ready.toBoolean
      if (v && r) {
        val p = io.avail.payload.toInt
        if (expectOrder) check(p == target, s"avail 乱序: got $p expect $target")
        check(sent.contains(p), s"avail 输出未发送指针 $p")
        got += p
        target = (target + 1) % config.bitmapNum
      }
    }
  }

  /** release 监视 + 信用累计：每笔计数恒为 W */
  def releaseMon(): Unit = {
    while (true) {
      clockDomain.waitSampling()
      if (io.release.valid.toBoolean) {
        val n = io.release.payload.toInt
        check(n == config.ramDataWidth, s"release 计数应为 W, got $n")
        released += n
      }
    }
  }
}