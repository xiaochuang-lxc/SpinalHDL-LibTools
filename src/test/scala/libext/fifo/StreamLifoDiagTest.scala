package libext.fifo

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

/**
 * 修复归档证据生成套件（**非回归用例**，不进 smoke/nightly/full）。
 *
 * 用途：为 `doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md`
 * 缺陷 1（T-D3 用 push 累计冒充栈内存量）与缺陷 2（T-C1 用 while 读沿前 occupancy 填满）
 * 产生**可复核的波形证据**：把两处 buggy 的 test 侧记账/判据写法在**不改动已修好用例**的前提下
 * 原样复现，仅把死等改成有界轮询，让波形完整记录「DUT 占用轨迹正确、test 计数与真实占用分歧」的那一刻。
 *
 * 运行（逐例独立进程 + 跑完立即复制 FST 留存，工作区会被下次编译清空）：
 *   java -Xms512m -Xmx2g -classpath <sbt-launch.jar> xsbt.boot.Boot \
 *     "testOnly libext.fifo.StreamLifoDiagTest -- -z \"T-DIAG1 缺陷1复现-push累计冒充栈内存量\""
 */
class StreamLifoDiagTest extends AnyFunSuite {

  private val simCfg = SimConfig
    .withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withFstWave

  private lazy val compiled82 = simCfg.compile(new StreamLifoSimEnv(8, 2))

  /**
   * 缺陷 1 复现：driveCycle 同拍双 fire 后「push 累计」比「栈内存量」多 1/轮，
   * 使 buggy 版 waitOcc(k) 等待一个 DUT 永不出现的占用值。逐阶段落盘分歧行。
   */
  test("T-DIAG1 缺陷1复现-push累计冒充栈内存量") {
    compiled82.doSim("T_D_DIAG1", 4) { dut =>
      dut.init("T-DIAG1", 4000)
      // 与 T-D3 相同的前导：occ=0 双 valid（仅 push fire）
      dut.driveCycle(Some(0xE0), true)
      dut.waitOcc(1)
      var pushed = 1 // buggy 语义：push 累计（正确写法应为栈内存量，同拍双 fire 后不变）
      for (k <- Seq(2, 4, 7)) {
        while (pushed < k) { dut.pushOne(0xF00 + pushed); pushed += 1 }
        // buggy 版的 waitOcc(k) 改有界轮询（原写法在此死等 → watchdog 100000 拍）
        var guard = 0
        while (dut.io.occupancy.toInt != k && guard < 40) { dut.clockDomain.waitSampling(); guard += 1 }
        dut.log(f"BUGGY-CHECK k=$k testCount=$pushed realOcc=${dut.io.occupancy.toInt}%2d waitOccReached=${guard < 40}")
        dut.driveCycle(Some(0xF80 + k), true)
        pushed += 1 // 同拍双 fire pop+push 净 0，此处 +1 制造分歧
      }
      dut.driveIdle()
      dut.clockDomain.waitSampling(4)
      dut.log(f"BUGGY-CHECK 收尾 realOcc=${dut.io.occupancy.toInt}%2d pushFire=${dut.totalPushFire} cmdFire=${dut.totalCmdFire}")
      dut.cmdN(dut.totalPushFire - dut.totalCmdFire) // 排空，保证 finish 守恒
      dut.finish()
    }
  }

  /**
   * 缺陷 2 复现：`while (io.occupancy.toInt < depth) pushOne(...)`——wake 后读到的是沿前快照，
   * 第 depth 笔 fire 沿仍读得 depth-1 → 循环多发起第 depth+1 笔，而满拍 push.ready=0，
   * 阻塞版 pushOne 即在其上等不可来的 fire（原 T-C1 watchdog 根因）。有界化后落盘「多写的第 9 笔卡住」。
   */
  test("T-DIAG2 缺陷2复现-while读沿前快照填满多写一笔") {
    compiled82.doSim("T_D_DIAG2", 12) { dut =>
      dut.init("T-DIAG2", 4000)
      val d = dut.envDepth
      var i = 0
      var stalledAt = -1
      var stalledCycles = 0
      var go = true
      while (go) {
        if (dut.io.occupancy.toInt >= d) go = false // buggy 判据：沿前快照
        else {
          // 非阻塞版 pushOne：写入后先走一拍（#= 下一沿才被采样），再逐拍看 ready，
          // 30 拍不 fire 即认定死等（原写法此处永挂 → watchdog 100000 拍）
          dut.io.popCmd.valid #= false
          dut.io.push.payload #= 0x950 + i
          dut.io.push.valid #= true
          dut.clockDomain.waitSampling()
          var guard = 1
          while (!dut.io.push.ready.toBoolean && guard < 31) { dut.clockDomain.waitSampling(); guard += 1 }
          val fired = dut.io.push.ready.toBoolean
          if (!fired) stalledCycles += guard - 1
          dut.io.push.valid #= false
          dut.log(f"BUGGY-CHECK attempt=${i + 1}%2d fired=$fired occSnapshot=${dut.io.occupancy.toInt}%2d stallCycles=$stalledCycles")
          i += 1
          if (!fired) { stalledAt = i; go = false }
        }
      }
      dut.driveIdle()
      dut.log(f"BUGGY-CHECK 结论 attempts=$i depth=$d fired=${dut.totalPushFire} 多写第$stalledAt 笔死等 $stalledCycles 拍")
      dut.cmdN(dut.totalPushFire)
      dut.finish()
      assert(dut.totalPushFire == d, s"仅 depth 笔应被接收（实测 ${dut.totalPushFire}）")
      assert(stalledAt == d + 1, s"死等发生在多写的第 ${d + 1} 笔（实测 $stalledAt）")
    }
  }
}
