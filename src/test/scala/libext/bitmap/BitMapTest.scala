package libext.bitmap

import org.scalatest.FunSuite
import spinal.core._
import spinal.core.sim._

/** BitMap 功能回归（Icarus 后端，Task 0 实证可用）。
  * 修正计划两处：① SimTimeout 单位为仿真时间（ns），周期 10ns 须按 周期数×10 换算（ClockDomain.scala:106 已核实）；
  * ② 发送前必须 waitInit()——spec 契约 init 期间 cmpl 由外部门控，init 未完发 cmpl 会被 init 写 0 覆盖丢 bit。 */
class BitMapTest extends FunSuite {
  val cfg = BitMapConfig(1024, 16)
  lazy val dutCompiled = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(cfg))

  test("normal ordered") {
    dutCompiled.doSim { dut =>
      SimTimeout(100000) // 10000 周期（发送 1024 + 等待 2048 + init/复位裕量）
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      for (i <- 0 until 1024) dut.sendCmpl(i)
      dut.clockDomain.waitSampling(2048)
      dut.check(dut.got.size == 1024, s"应输出全部 1024 指针, got ${dut.got.size}")
      dut.check(dut.released.sum >= 1024, s"release 信用应 ≥1024（64 entry×W16）, got ${dut.released.sum}")
    }
  }

  test("random out-of-order") {
    dutCompiled.doSim { dut =>
      SimTimeout(200000) // 20000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val order = simRandom.shuffle((0 until 1024).toList)
      for (i <- order) dut.sendCmpl(i)
      dut.clockDomain.waitSampling(4096)
      dut.check(dut.got.size == 1024, s"乱序完成仍应保序输出全部 1024 指针, got ${dut.got.size}")
    }
  }

  test("backpressure halt") {
    dutCompiled.doSim { dut =>
      SimTimeout(300000) // 30000 周期（间歇反压拉长发送 + 8192 等待）
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      fork {
        for (i <- 0 until 1024) {
          dut.sendCmpl(i)
          if (i % 7 == 0) {
            dut.io.avail.ready #= false
            dut.clockDomain.waitSampling(3)
            dut.io.avail.ready #= true
          }
        }
      }
      dut.clockDomain.waitSampling(8192)
      dut.check(dut.got.size == 1024, s"反压下仍应输出全部 1024 指针, got ${dut.got.size}")
    }
  }
}