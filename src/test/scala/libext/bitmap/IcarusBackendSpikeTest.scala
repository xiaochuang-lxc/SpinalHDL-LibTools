package libext.bitmap

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

/** Task 0 硬门禁：实证 withIVerilog 后端运行时可用（IVerilogBackend 源码警告执行不兼容）。
  * 通过则保留为回归；失败必须停下回报，不得继续 DV 后续任务。 */
class IcarusBackendSpikeTest extends AnyFunSuite {
  test("icarus backend spike") {
    SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
      .withIVerilog.withWave.compile(new BitMap(BitMapConfig(64, 16))).doSim { dut =>
      SimTimeout(10000)
      dut.io.cmpl.valid #= false
      dut.io.avail.ready #= false // 反压保持：avail 输出后 valid 应持续高（ready=true 时一拍即 fire，80 拍后读 valid 必为低）
      dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(20)
      dut.io.cmpl.payload #= 0
      dut.io.cmpl.valid #= true
      dut.clockDomain.waitSampling()
      dut.io.cmpl.valid #= false
      dut.clockDomain.waitSampling(80)
      val availValid = dut.io.avail.valid.toBoolean
      val availPayload = dut.io.avail.payload.toInt
      println("[spike] avail.valid=" + availValid + " payload=" + availPayload)
      // 避开 scalatest 3.0.8 带 clue 的 assert 宏（与 classpath scalactic 不兼容，NoSuchMethodError）
      if (!availValid || availPayload != 0) throw new AssertionError("[spike] entry0 bit0 cmpl 后 avail 应保序输出指针 0（反压下 valid 保持）")
    }
  }

  /** Task 0 Step 4：实证 Icarus buffered write 采样时序。
    * 源码依据（SimManager.scala）：readBypass 全局 HashMap（:139），但更新在 commandBuffer flush 时（:327-330，
    * 同沿全部线程执行完之后）；#= 仅入队闭包（:180/185）。预期：同线程写后立即读、双线程同沿读均见沿前旧值。 */
  test("icarus buffered write probe") {
    SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
      .withIVerilog.compile(new BitMap(BitMapConfig(64, 16))).doSim { dut =>
      SimTimeout(10000)
      dut.io.cmpl.valid #= false
      dut.io.avail.ready #= false
      dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(20)

      // 探针1：同线程写后立即读（若 readBypass 在 #= 时即更新则读 true；若 flush 延迟则读旧值 false）
      dut.io.cmpl.valid #= true
      val probe1 = dut.io.cmpl.valid.toBoolean
      println("[probe1] same-thread read-after-write = " + probe1)
      // 门禁断言：flush 延迟语义（写后读应见旧值），语义变更须报警
      if (probe1) throw new AssertionError("[probe1] 写后读应见旧值（flush 延迟语义已变）")
      dut.clockDomain.waitSampling(2) // 让 true 生效并稳定
      dut.io.cmpl.valid #= false
      dut.clockDomain.waitSampling(2) // false 稳定

      // 探针2：双线程同沿—monitor 先 fork，与 main 同一沿唤醒；main 唤醒后写 true，monitor 同沿读
      var monSameEdge = true  // 初值取反，确保被赋值
      var monNextEdge = false
      fork {
        dut.clockDomain.waitSampling()
        monSameEdge = dut.io.cmpl.valid.toBoolean
        dut.clockDomain.waitSampling()
        monNextEdge = dut.io.cmpl.valid.toBoolean
      }
      dut.clockDomain.waitSampling()
      dut.io.cmpl.valid #= true // 与 monitor 第一次唤醒同沿写入
      dut.clockDomain.waitSampling(3)
      println("[probe2] monitor same-edge read = " + monSameEdge + ", next-edge read = " + monNextEdge)
      println("[probe] 结论：同沿读" + (if (!monSameEdge) "见沿前旧值（与 Verilator 一致快照语义）" else "见 bypass 新值（需防同沿串扰）"))
      // 门禁断言：同沿一致快照语义（§14.5 范式前提），语义变更须报警
      if (monSameEdge || !monNextEdge) throw new AssertionError("[probe2] Icarus 同沿快照语义已变：same=" + monSameEdge + " next=" + monNextEdge)
    }
  }

  /** Task 0 Step 5：实证 X 态读取语义。源码依据（VpiPlugin.cpp read_cmd_raw）：X/Z 位打 warning 后
    * 经 sanitize_byte_str 随机替换 0/1（seed 关联），不抛异常。用无 init 寄存器制造 X 实证。 */
  test("icarus x read probe") {
    class XProbe extends Component {
      val io = new Bundle {
        val en = in Bool()
        val d  = in UInt(8 bits)
        val q  = out UInt(8 bits)
        val qb = out Bool()
      }
      val r = Reg(UInt(8 bits)) // 无 init → 复位后仍 X
      when(io.en) { r := io.d }
      io.q  := r
      io.qb := r(0)
    }
    SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
      .withIVerilog.compile(new XProbe).doSim { dut =>
      SimTimeout(10000)
      dut.io.en #= false
      dut.io.d #= 0
      dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(4) // 复位后 r 仍 X（无 init）
      val xInt = try { "value=" + dut.io.q.toInt } catch { case e: Throwable => "threw: " + e }
      val xBool = try { "value=" + dut.io.qb.toBoolean } catch { case e: Throwable => "threw: " + e }
      println("[xprobe] X UInt.toInt → " + xInt)
      println("[xprobe] X Bool.toBoolean → " + xBool)
      // 门禁断言：X 读不抛异常（返回随机值）——X 断言走波形的前提，语义变更须报警
      if (xInt.startsWith("threw") || xBool.startsWith("threw")) throw new AssertionError("[xprobe] X 读应不抛异常（语义已变）: " + xInt + " / " + xBool)
      dut.io.en #= true
      dut.io.d #= 0xA5
      dut.clockDomain.waitSampling(2)
      dut.io.en #= false
      dut.clockDomain.waitSampling()
      println("[xprobe] 写入后 q=" + dut.io.q.toInt.toHexString + "（应 a5）")
      if (dut.io.q.toInt != 0xA5) throw new AssertionError("[xprobe] 写入后读回应为 0xA5")
    }
  }
}