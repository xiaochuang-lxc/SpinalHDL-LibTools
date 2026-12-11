package libext.fifo

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import tb.vsc.randomizer.RandState

import java.io.File
import scala.collection.mutable.ArrayBuffer

/**
 * StreamLifo 验证套件（计划 doc/verif_plan/StreamLifo.md §4，12 case）。
 * 逐例隔离运行（§16 FST 进程隔离）：testOnly libext.fifo.StreamLifoTest -- -z "<完整用例名>"
 * 工程约定三件套 SpinalConfig(nameWhenByFile=false, genLineComments=true, mergeSyncProcess=false)。
 */
class StreamLifoTest extends AnyFunSuite {

  private val simCfg = SimConfig
    .withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withFstWave

  private lazy val compiled82  = simCfg.compile(new StreamLifoSimEnv(8, 2))
  private lazy val compiled83  = simCfg.compile(new StreamLifoSimEnv(8, 3))
  private lazy val compiled84  = simCfg.compile(new StreamLifoSimEnv(8, 4))
  private lazy val compiled162 = simCfg.compile(new StreamLifoSimEnv(16, 2))
  private lazy val compiled22  = simCfg.compile(new StreamLifoSimEnv(2, 2))

  // ---------------- T-D0 smoke ----------------
  test("T-D0 smoke 基本LIFO") {
    compiled82.doSim("T_D0", 1) { dut =>
      dut.init("T-D0")
      dut.pushOne(0xAA)
      dut.clockDomain.waitSampling(2)
      dut.pushOne(0xBB)
      dut.clockDomain.waitSampling(2)
      dut.pushOne(0xCC)
      dut.clockDomain.waitSampling(2)
      assert(dut.io.occupancy.toInt == 3, "3 笔压入后 occ==3（沿前快照）")
      dut.cmdOne()
      dut.cmdOne()
      dut.cmdOne()
      dut.finish()
      assert(dut.totalRsp == 3, "3 笔 cmd 恰 3 笔 rsp，值/延迟/顺序 C,B,A 由逐拍 checker 断言")
    }
  }

  // ---------------- T-D1 满/空边界当拍语义 ----------------
  test("T-D1 满空边界当拍反压") {
    compiled82.doSim("T_D1", 2) { dut =>
      dut.init("T-D1")
      for (i <- 0 until 8) dut.pushOne(0x100 + i) // 空→满每拍 fire（TP-5.3）
      dut.waitOcc(8)
      // 满拍持续 push.valid 4 拍零 fire（TP-1.2）
      var fired = 0
      for (_ <- 0 until 4) {
        val (pf, _) = dut.driveCycle(Some(0xFFF), false)
        if (pf) fired += 1
      }
      assert(fired == 0, "满拍持续 valid 不得接收")
      dut.cmdOne() // 弹 1 笔
      dut.clockDomain.waitSampling(1)
      assert(dut.io.push.ready.toBoolean, "cmd fire 后次拍 push.ready 恢复 1")
      dut.driveIdle()
      dut.cmdN(7) // 排空
      // 空拍持续 cmd.valid ≥N+4 拍零 fire（TP-2.2）
      var cf = 0
      for (_ <- 0 until 6) {
        val (_, f) = dut.driveCycle(None, true)
        if (f) cf += 1
      }
      assert(cf == 0, "空拍持续 cmd.valid 不得 fire")
      dut.driveIdle()
      dut.clockDomain.waitSampling(4)
      assert(!dut.io.popRsp.valid.toBoolean, "空栈排空后零虚假 rsp")
      dut.finish()
    }
  }

  // ---------------- T-D2 occ=1 同拍槽复用 ----------------
  test("T-D2 occ1同拍槽复用旧值弹出") {
    compiled82.doSim("T_D2", 3) { dut =>
      dut.init("T-D2")
      dut.pushOne(0x11)
      dut.waitOcc(1)
      val (pf, cf) = dut.driveCycle(Some(0x22), true) // 同拍 push B + cmd
      assert(pf && cf, "occ=1 同拍双 fire")
      dut.clockDomain.waitSampling(1)
      assert(dut.io.occupancy.toInt == 1, "同拍双 fire occ 净 0")
      // rsp=A(0x11) 于 t0+2 交付、B 成新顶由 checker 断言；再弹验证 B
      dut.cmdOne()
      dut.finish()
      assert(dut.reuseCnt >= 1, "CV-reuse 命中")
    }
  }

  // ---------------- T-D3 中间水位同拍 + 边界判定表 ----------------
  test("T-D3 中间水位同拍与边界判定表") {
    compiled82.doSim("T_D3", 4) { dut =>
      dut.init("T-D3")
      // occ=0 双 valid → 仅 push fire（TP-4.3 判定表行 1）
      val (pf0, cf0) = dut.driveCycle(Some(0xE0), true)
      assert(pf0 && !cf0, "空拍双 valid 仅 push fire")
      dut.waitOcc(1)
      // occ=2/4/7 同拍双 fire（TP-4.2）——**栈内存量**计数（首轮教训：误用 push 累计计数，
      // 同拍双 fire 下 pop+push 净 0 而 push 计数 +1 → 高估 1 笔/轮，后续 waitOcc 永久挂死）
      var inStack = 1
      for (k <- Seq(2, 4, 7)) {
        while (inStack < k) { dut.pushOne(0xF00 + inStack); inStack += 1 }
        dut.waitOcc(k)
        val (pf, cf) = dut.driveCycle(Some(0xF80 + k), true)
        assert(pf && cf, s"occ=$k 同拍双 fire 应双双成立")
      }
      // occ=depth 双 valid → 仅 cmd fire（TP-4.3 判定表行 2）
      while (inStack < 8) { dut.pushOne(0xFA0 + inStack); inStack += 1 }
      dut.waitOcc(8)
      val (pfF, cfF) = dut.driveCycle(Some(0xFFE), true)
      assert(!pfF && cfF, "满拍双 valid 仅 cmd fire")
      dut.driveIdle()
      dut.cmdN(7) // 满拍 driveCycle 已弹 1，余 7（checker 全程断言值/延迟）
      dut.finish()
    }
  }

  // ---------------- T-D4 在途窗口定向（S2/S3/S4；N=2 与 N=4） ----------------
  test("T-D4 在途窗口定向S2S3S4") {
    compiled82.doSim("T_D4", 5) { dut =>
      dut.init("T-D4")
      // S2：cmd 弹 B2 在途，t0+1 push C3 复用同地址 → rsp B2，后续 pop 得 C3
      dut.pushOne(0xA1); dut.pushOne(0xB2)
      dut.cmdOne() // t0 弹 0xB2
      val (pf, _) = dut.driveCycle(Some(0xC3), false) // t0+1 push C3
      assert(pf, "S2 窗口 push 应 fire")
      dut.cmdOne() // pop C3
      dut.cmdOne() // pop A1
      dut.clockDomain.waitSampling(3)
      // S3：push D4 于 t0，cmd fire 于 t0+1 → rsp D4（TP-3.2）
      dut.pushOne(0xD4)
      dut.cmdOne()
      dut.clockDomain.waitSampling(3)
      // S4：连发 cmd 在途穿插 push（TP-3.3）
      dut.pushN(3, 0x41)
      dut.driveCycle(None, true)        // 弹 43
      dut.driveCycle(Some(0x51), true)  // 弹 42 同拍 push 51
      dut.driveCycle(Some(0x52), false) // push 52
      dut.driveCycle(None, true)        // 弹 52
      dut.cmdN(2)                       // 弹 51、41
      dut.finish()
      assert(dut.totalCmdFire == 9 && dut.totalRsp == 9, "S2(3)+S3(1)+S4(5) 全部 cmd/rsp 一一对应")
    }
    // N=4 窗口形态：先连发 3 cmd 堆积在途，首 rsp 返回前/同拍 push → inflight ∈ [2,N-1] 与 N bin 实证
    compiled84.doSim("T_D4_N4", 5) { dut =>
      dut.init("T-D4-N4")
      dut.pushN(6, 0x31)
      dut.driveCycle(None, true)                    // E1 弹（due E5）
      dut.driveCycle(None, true)                    // E2 弹（due E6）
      dut.driveCycle(None, true)                    // E3 弹（due E7）
      val (pf3, _) = dut.driveCycle(Some(0x60), true)  // E4 同拍 cmd(第4弹,due E8)+push：在途=4 → N bin
      assert(pf3, "E4 同拍 cmd+push 应双 fire")
      val (pf4, _) = dut.driveCycle(Some(0x61), false) // E5 push：首笔已回(dequeue)，在途=3 → [2,N-1] bin
      assert(pf4, "E5 窗口 push 应 fire")
      dut.cmdN(3)
      dut.clockDomain.waitSampling(8)
      dut.finish()
      assert(dut.inflightBins.getOrElse(2, 0) + dut.inflightBins.getOrElse(3, 0) > 0 &&
        dut.inflightBins.getOrElse(4, 0) > 0,
        s"N=4 在途≥2/N bin 未命中: ${dut.inflightBins}")
    }
  }

  // ---------------- T-D5 稳态吞吐 ----------------
  test("T-D5 稳态吞吐零气泡") {
    compiled162.doSim("T_D5", 6) { dut =>
      dut.init("T-D5")
      dut.pushN(6, 0x500) // 预压 ≥N+4
      dut.waitOcc(6)
      // 连续弹出窗口：cmd.valid 恒 8 拍，6 fire；rsp 图案 00111111（TP-5.1 零气泡）
      var cmdFires = 0
      val rspPattern = ArrayBuffer[Int]()
      for (_ <- 0 until 8) {
        val (_, cf) = dut.driveCycle(None, true)
        if (cf) cmdFires += 1
        rspPattern += (if (dut.io.popRsp.valid.toBoolean) 1 else 0)
      }
      dut.driveIdle()
      assert(cmdFires == 6, s"窗口内 6 笔 cmd 每拍 fire，实际 $cmdFires")
      assert(rspPattern.mkString == "00111111", s"rsp 零气泡图案违例: ${rspPattern.mkString}")
      // occ=8 双端每拍 fire ≥64 拍（TP-5.2）
      dut.pushN(8, 0x600)
      dut.waitOcc(8)
      var both = 0
      for (i <- 0 until 64) {
        val (pf, cf) = dut.driveCycle(Some(0x6FF + i), true)
        if (pf && cf) both += 1
        if (i >= 2) assert(dut.io.popRsp.valid.toBoolean, s"稳态窗口第 $i 拍出现气泡")
      }
      assert(both == 64, s"双端 fire 率应为 1.0，实际 $both/64")
      dut.driveIdle()
      dut.clockDomain.waitSampling(8)
      assert(dut.io.occupancy.toInt == 8, "同拍稳态 occ 恒定 8")
      dut.cmdN(8) // 排空
      dut.finish()
    }
  }

  // ---------------- T-D6 中途复位 ----------------
  test("T-D6 中途复位废弃在途") {
    compiled82.doSim("T_D6", 7) { dut =>
      dut.init("T-D6")
      dut.pushN(4, 0x700)
      dut.driveCycle(None, true) // t0 弹 1 笔，在途未回
      dut.driveIdle()            // 拉低 cmd.valid（E+1 生效）
      dut.clockDomain.waitSampling(1) // 沉淀一拍：checker 回调确定已完成上一沿更新（同沿读序无保证）
      dut.doReset(5)
      dut.checkResetState()
      // 释放后 N+4 拍 rsp.valid 恒 0（TP-6.3 在途废弃）
      for (i <- 0 until 6) {
        dut.clockDomain.waitSampling(1)
        assert(!dut.io.popRsp.valid.toBoolean, s"复位后第 $i 拍出现虚假 rsp")
      }
      // 复用 smoke
      dut.pushOne(0xD5)
      dut.cmdOne()
      dut.clockDomain.waitSampling(3)
      dut.finish()
      assert(dut.rstInflightCnt >= 1, "CV-rst-inflight 未命中")
    }
  }

  // ---------------- T-D7 生成产物 readFirst 形态核对（静态） ----------------
  test("T-D7 生成产物readFirst形态") {
    compiled82.doSim("T_D7", 8) { dut =>
      dut.init("T-D7")
      dut.pushOne(1); dut.cmdOne(); dut.finish()
    }
    // 实证目录形态：rtl 按编译类名落盘（simWorkspace/StreamLifoSimEnv/rtl），非 doSim 名目录
    val rtlDir = new File("simWorkspace/StreamLifoSimEnv/rtl")
    assert(rtlDir.isDirectory, s"RTL 目录不存在: ${rtlDir.getAbsolutePath}")
    val vFiles = Option(rtlDir.listFiles).map(_.filter(f =>
      f.getName.endsWith(".v") || f.getName.endsWith(".sv")).toSeq).getOrElse(Seq.empty)
    assert(vFiles.nonEmpty, "无生成 RTL 文件")
    val lines = vFiles.map(f => io.Source.fromFile(f).mkString)
      .flatMap(_.split("\n")).toIndexedSeq
    val writeRe = """(\w*mem\w*)\s*\[[^\]]+\]\s*<=""".r
    val memNames = lines.flatMap(l => writeRe.findAllMatchIn(l).map(_.group(1))).distinct
    assert(memNames.nonEmpty, "生成 RTL 未找到 mem 写语句（形态异常，需人工核对）")
    memNames.foreach { m =>
      val wIdx = lines.indices.filter(i => writeRe.findFirstIn(lines(i)).map(_ => lines(i).contains(m + "[")).getOrElse(false))
      val readRe = ("<=\\s*" + m + """\s*\[""").r
      val rIdx = lines.indices.filter(i => readRe.findFirstIn(lines(i)).isDefined)
      assert(rIdx.nonEmpty, s"$m 无读语句")
      wIdx.foreach { w =>
        val before = rIdx.filter(_ < w)
        assert(before.nonEmpty, s"$m 首笔为写：mem 读不在写之前（非 readFirst 形态）")
        val sameBlock = !lines.slice(before.last, w).exists(_.contains("always"))
        assert(sameBlock, s"$m 读(l${before.last})与写(l$w)不在同一 always 块（违反设计 C2）")
      }
    }
    info(s"readFirst 形态核对通过：mem=${memNames.mkString(",")}，共 ${lines.length} 行")
  }

  // ---------------- T-R1 约束随机 soak（seeds 1..8，5000 ops/seed） ----------------
  for (seed <- 1 to 8) {
    test(s"T-R1 约束随机soak seed=$seed") {
      compiled82.doSim(s"T_R1_s$seed", seed) { dut =>
        dut.init(s"T-R1-s$seed", timeoutCycles = 60000)
        val stim = new StreamLifoStim
        stim.setRandState(RandState(seed.toLong))
        dut.randomSoak(5000, stim)
        dut.finish()
        assert(dut.totalPushFire >= 10 * 8, s"CV-wrap: push ops ${dut.totalPushFire} < 10×depth")
        assert(dut.cg.goalReached, s"vsc goalReached 未达标，coverage=${dut.cg.getCoverage}%\n${dut.cg.report}")
      }
    }
  }

  // ---------------- T-C1 角配置回归 ----------------
  private def cornerSkeleton(dut: StreamLifoSimEnv, tag: String): Unit = {
    dut.init(tag)
    val d = dut.envDepth
    // 基本 LIFO（T-D0 骨架）
    val n = math.min(3, d)
    dut.pushN(n, 0x900)
    dut.cmdN(n)
    dut.clockDomain.waitSampling(dut.envReadLatency + 2)
    // 满边界：固定笔数填满（首轮教训：while 读 occupancy 得沿前快照、滞后 1 拍 → 多压 1 笔且
    // cmdN 计数差 1 → pushOne/cmdOne 永久阻塞）
    for (i <- 0 until d) dut.pushOne(0x950 + i)
    dut.waitOcc(d)
    val (pfF, cfF) = dut.driveCycle(Some(0x9FE), true)
    assert(!pfF && cfF, s"$tag 满拍双 valid：push 必不 fire、cmd 必 fire")
    dut.driveIdle()
    dut.cmdN(d - 1) // 满拍 driveCycle 已弹 1
    // 释放窗口：等排空后 occ=0（cmd 拉低已生效，无新 fire）
    dut.waitOcc(0)
    // 空拍双 valid 仅 push（同拍 cmd 因 cmd.ready=0 不 fire，cnt+1 成立）
    val (pf0, cf0) = dut.driveCycle(Some(0x9AB), true)
    assert(pf0 && !cf0, s"$tag 空拍双 valid：cmd 必不 fire")
    // S2 窗口：cmd 弹在途，次拍 push 复用（cmdOne 阻塞保证 occ≥1）
    dut.cmdOne()
    val (pfW, _) = dut.driveCycle(Some(0x9CD), false)
    assert(pfW, s"$tag S2 窗口 push fire")
    dut.cmdN(1) // 弹 push 的 0x9CD（守恒：cmd fire = 3+n+1 + 1）
    dut.finish()
  }

  test("T-C1 角配置 depth2 N2") { compiled22.doSim("T_C1_d2n2", 9)  { d => cornerSkeleton(d, "T-C1(2,2)") } }
  test("T-C1 角配置 depth8 N3") { compiled83.doSim("T_C1_d8n3", 10) { d => cornerSkeleton(d, "T-C1(8,3)") } }
  test("T-C1 角配置 depth8 N4") { compiled84.doSim("T_C1_d8n4", 11) { d => cornerSkeleton(d, "T-C1(8,4)") } }
  test("T-C1 角配置 depth16 N2") { compiled162.doSim("T_C1_d16n2", 12) { d => cornerSkeleton(d, "T-C1(16,2)") } }

  // ---------------- T-N1 非法参数负测试 ----------------
  test("T-N1 非法参数elaboration拒绝") {
    Seq((8, 1), (1, 2), (3, 2), (6, 2)).foreach { case (d, n) =>
      val e = intercept[Throwable] {
        SpinalConfig(targetDirectory = s"simWorkspace/tmp/T_N1_${d}_$n")
          .generateVerilog(new StreamLifo(StreamLifoConfig(UInt(16 bits), d, n)))
      }
      info(s"非法配置 (depth=$d, N=$n) 拒绝: ${e.getClass.getSimpleName}: ${Option(e.getMessage).getOrElse("").take(160)}")
      assert(e.isInstanceOf[IllegalArgumentException] || e.isInstanceOf[spinal.core.SpinalExit] ||
        Option(e.getMessage).exists(m => m.toLowerCase.contains("require") || m.toLowerCase.contains("assertion")),
        s"(depth=$d, N=$n) 异常类型/消息不符合 require 失败预期: ${e.getClass.getName}")
    }
  }

  // ---------------- T-O1 X 态观测（iverilog，观测项不做 pass/fail） ----------------
  test("T-O1 X态观测iverilog") {
    val cfgIV = SimConfig
      .withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
      .withIVerilog.withWave
    cfgIV.compile(new StreamLifoSimEnv(8, 2)).doSim("T_O1", 13) { dut =>
      dut.init("T-O1")
      // 复位后未 push：观测 rsp payload 原始值（X 预期，§14.6 Icarus X 读返回随机值，仅记录）
      val raw = try { "0x" + dut.io.popRsp.payload.toBigInt.toString(16) } catch { case e: Throwable => s"<${e.getClass.getSimpleName}>" }
      dut.log(s"[观测] rsp.valid=${dut.io.popRsp.valid.toBoolean} 未 push 期 payload=$raw（不判据，波形留证 VCD）")
      dut.pushOne(0xAB)
      dut.cmdOne()
      dut.finish()
    }
  }
}
