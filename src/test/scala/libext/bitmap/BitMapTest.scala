package libext.bitmap

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import scala.collection.mutable

/** BitMap 功能回归（Icarus 后端，Task 0 实证可用）。
  * 修正计划两处：① SimTimeout 单位为仿真时间（ns），周期 10ns 须按 周期数×10 换算（ClockDomain.scala:106 已核实）；
  * ② 发送前必须 waitInit()——spec 契约 init 期间 cmpl 由外部门控，init 未完发 cmpl 会被 init 写 0 覆盖丢 bit。 */
class BitMapTest extends AnyFunSuite {
  val cfg = BitMapConfig(1024, 16)
  lazy val dutCompiled = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(cfg))
  lazy val dualCompiled = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(BitMapConfig(1024, 16, dualRamEn = true)))
  lazy val dumpCompiled = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(BitMapConfig(1024, 16, dumpEn = true)))
  // DE parked 边界变体：depth=2（回绕==旧地址）、小 W 非 2 幂 depth（早轮换/显式回绕）
  lazy val depth2Single = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(BitMapConfig(4, 2)))
  lazy val depth2Dual = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(BitMapConfig(4, 2, dualRamEn = true, dumpEn = true)))
  lazy val smallWCompiled = SimConfig.withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false))
    .withIVerilog.withWave.compile(new BitMapSimEnv(BitMapConfig(6, 2, dualRamEn = true, dumpEn = true)))

  /** 信用闭环驱动：按 order 序列发送，每 entry 初始信用 W，第 k 笔 release 恢复 entry k%depth 信用 W。
    * 每拍先读 release 快照恢复信用再按信用发一笔（写入下一沿被采样，严格晚于 release fire 沿）。 */
  def runCreditLoop(dut: BitMapSimEnv, order: Seq[Int]): Unit = {
    fork {
      val entryCredit = Array.fill(dut.config.depth)(dut.config.ramDataWidth)
      var relIdx = 0; var idx = 0
      while (idx < order.size) {
        dut.clockDomain.waitSampling()
        if (dut.io.release.valid.toBoolean) {
          entryCredit(relIdx % dut.config.depth) += dut.io.release.payload.toInt
          relIdx += 1
        }
        val p = order(idx); val e = p / dut.config.ramDataWidth
        if (entryCredit(e) > 0) {
          entryCredit(e) -= 1
          dut.io.cmpl.payload #= p
          dut.io.cmpl.valid #= true
          dut.sent += p
          idx += 1
        } else {
          dut.io.cmpl.valid #= false
        }
      }
      dut.clockDomain.waitSampling() // 让最后一笔被采样再拉低（同沿入队 true+false 会被 flush 覆盖丢笔）
      dut.io.cmpl.valid #= false
    }
  }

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

  /** release-before-reissue 闭环：首轮初始信用 W/entry；后续每 entry 仅在对应 release 到达后复用。
    * release 不携带 entry ID，但释放序=消耗序（单 RAM rotate 序 / 双 RAM clr 扫描序），第 k 笔 release 对应 entry k%depth。
    * 驱动每拍先读 release 快照恢复信用，再按信用发一笔（写入下一沿被采样，严格晚于 release fire 沿）。 */
  test("release flow-control reuse") {
    dutCompiled.doSim { dut =>
      SimTimeout(300000) // 30000 周期（4 轮×1024 笔 + 排空裕量）
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val target = 4096 // 4 轮全量复用
      runCreditLoop(dut, (0 until target).map(_ % cfg.bitmapNum))
      dut.clockDomain.waitSampling(12000)
      dut.check(dut.sent.size == target, s"应发送 $target 笔, got ${dut.sent.size}")
      dut.check(dut.got.size == target, s"闭环复用仍应保序输出全部 $target 指针, got ${dut.got.size}")
      dut.check(dut.released.sum == target, s"release 累计应等于完成总数 $target, got ${dut.released.sum}")
    }
  }

  /** 双 RAM 多轮乱序：轮间信用门控（release-before-reissue 契约），availMon 循环 target 校验无重复/乱序。
    * 修正计划：原片段轮间无 release 门控属契约违例（clr 写 0 会抹掉未清 entry 的新 cmpl 位致丢 bit 死锁）。 */
  test("dual-ram clear no duplicate") {
    dualCompiled.doSim { dut =>
      SimTimeout(300000) // 30000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val order = (0 until 3).flatMap(_ => simRandom.shuffle((0 until 1024).toList))
      runCreditLoop(dut, order)
      dut.clockDomain.waitSampling(16384)
      dut.check(dut.got.size == 3072, s"3 轮乱序应保序输出 3072 指针, got ${dut.got.size}")
      dut.check(dut.released.sum == 3072, s"双 RAM release 累计应==3072, got ${dut.released.sum}")
    }
  }

  /** 双 RAM 4 轮乱序压力 + clr_pending 峰值实测（parked(DV)：验证 D6 契约内 clr_pending≤depth-2、clr_full 不可达，
    * 为用户「先保留 clr_full」后续移除决策提供实测依据）。 */
  test("dual-ram clear keep-up under burst") {
    dualCompiled.doSim { dut =>
      SimTimeout(400000) // 40000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      var peak = 0
      fork {
        while (true) {
          dut.clockDomain.waitSampling()
          val v = dut.clr_pending.toInt
          if (v > peak) peak = v
        }
      }
      val order = (0 until 4).flatMap(_ => simRandom.shuffle((0 until 1024).toList))
      runCreditLoop(dut, order)
      dut.clockDomain.waitSampling(20000)
      dut.check(dut.got.size == 4096, s"4 轮乱序压力应保序输出 4096 指针, got ${dut.got.size}")
      dut.check(dut.released.sum == 4096, s"release 累计应==4096, got ${dut.released.sum}")
      println(s"[clr_peak] clr_pending 峰值=$peak（depth=${cfg.depth}，clr_full 阈值=${cfg.depth - 1}）")
      dut.check(peak <= cfg.depth - 2, s"D6 契约内 clr_pending 应≤depth-2=${cfg.depth - 2}, 实测峰值 $peak")
    }
  }

  /** dump 静态全量值校验：反压停输出/轮换，cmpl 已知集合后连续查询全部 1024 指针（多笔在途），
    * 响应逐位==集合成员（覆盖 buffer 命中 entry0/1 + RAM 命中 + 非命中 + 同序无丢）。 */
  test("dump static hit miss in-order") {
    dumpCompiled.doSim { dut =>
      SimTimeout(300000) // 30000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      dut.io.avail.ready #= false // 无输出无轮换， bitmap 状态静态化
      val set = simRandom.shuffle((0 until 1024).toList).take(300).toSet
      for (p <- set.toList.sorted) dut.sendCmpl(p)
      dut.clockDomain.waitSampling(8) // 末笔 cmpl RMW 写落地（fire+3）
      val rsp = mutable.ArrayBuffer[Boolean]()
      fork {
        while (true) {
          dut.clockDomain.waitSampling()
          if (dut.io.dumpRsp.valid.toBoolean) rsp += dut.io.dumpRsp.payload.toBoolean
        }
      }
      fork {
        for (q <- 0 until 1024) {
          dut.io.dump.payload #= q
          dut.io.dump.valid #= true
          dut.clockDomain.waitSamplingWhere(dut.io.dump.ready.toBoolean)
        }
        dut.io.dump.valid #= false // waitSamplingWhere 返回即 fire 沿，立即拉低；再 waitSampling 会多采一笔（波形证实 1025 根因）
      }
      dut.clockDomain.waitSampling(4096)
      dut.check(rsp.size == 1024, s"dump 响应数应==1024（同序无丢）, got ${rsp.size}")
      for (i <- 0 until 1024) {
        dut.check(rsp(i) == set.contains(i), s"dump[$i] 应==${set.contains(i)}, got ${rsp(i)}")
      }
    }
  }

  /** dump 混合流量（parked(DV)：多笔 dump 在途+轮换窗口+cmpl 混合）：单轮乱序 cmpl + 2048 笔随机查询并发。
    * 校验：响应数==fire 数（无丢）、按 fire 序配对、true⇒该指针已 cmpl（无虚假 1）、avail 保序不受干扰。
    * 值精确性角落（fire 后轮换拍 cmpl 的线性化语义）见 DE ledger parked，不做逐拍值断言。 */
  test("dump mixed traffic no loss") {
    dumpCompiled.doSim { dut =>
      SimTimeout(400000) // 40000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val fired = mutable.ArrayBuffer[Int]()
      val rsp = mutable.ArrayBuffer[Boolean]()
      fork {
        while (true) {
          dut.clockDomain.waitSampling()
          if (dut.io.dumpRsp.valid.toBoolean) rsp += dut.io.dumpRsp.payload.toBoolean
        }
      }
      fork {
        for (k <- 0 until 2048) {
          val q = simRandom.nextInt(1024)
          dut.io.dump.payload #= q
          dut.io.dump.valid #= true
          dut.clockDomain.waitSamplingWhere(dut.io.dump.ready.toBoolean)
          fired += q
        }
        dut.io.dump.valid #= false // 同上：fire 沿立即拉低防末笔重采
      }
      fork {
        for (p <- simRandom.shuffle((0 until 1024).toList)) dut.sendCmpl(p)
      }
      dut.clockDomain.waitSampling(20000)
      dut.check(rsp.size == fired.size, s"混合流量下响应数应==fire 数 ${fired.size}, got ${rsp.size}")
      for (i <- rsp.indices) {
        if (rsp(i)) dut.check(dut.sent.contains(fired(i)), s"dump 响应 true 但指针 ${fired(i)} 未 cmpl（虚假 1）")
      }
      dut.check(dut.got.size == 1024, s"dump 干扰下 avail 仍应保序输出 1024, got ${dut.got.size}")
    }
  }

  /** init 回归：早期不 done、完成后全 RAM 清 0（单 RAM）。 */
  test("init clears ram and asserts done") {
    dutCompiled.doSim { dut =>
      SimTimeout(100000) // 10000 周期
      dut.init(); dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(20)
      dut.check(!dut.io.init_done.toBoolean, "init 早期（20 拍 < depth64 扫描）不应 done")
      dut.clockDomain.waitSampling(2048)
      dut.check(dut.io.init_done.toBoolean, "init 应完成")
      for (a <- 0 until dut.config.depth) {
        dut.check(getBigInt(dut.ram0.mem, a) == 0, s"RAM[$a] 应清 0")
      }
    }
  }

  /** init 回归（双 RAM）：两份镜像均清 0。 */
  test("init clears both rams dual") {
    dualCompiled.doSim { dut =>
      SimTimeout(100000)
      dut.init(); dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(2048)
      dut.check(dut.io.init_done.toBoolean, "双 RAM init 应完成")
      for (a <- 0 until dut.config.depth) {
        dut.check(getBigInt(dut.ram0.mem, a) == 0, s"ram0[$a] 应清 0")
        dut.check(getBigInt(dut.ram1.mem, a) == 0, s"ram1[$a] 应清 0")
      }
    }
  }

  /** X 态场景（Task 0 实证：X 读返回随机值不抛异常，故 X 断言必须走波形）：
    * ① init 前 avail_payload 为 X；② init_done 后 avail_payload/ram0_rdata_payload/avail_valid 无 X/Z。 */
  test("x state pre-init eliminated post-init") {
    dutCompiled.doSim { dut =>
      SimTimeout(100000)
      dut.init(); dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling(20)
      dut.check(!dut.io.init_done.toBoolean, "init 早期不应 done")
      dut.waitInit()
      dut.clockDomain.waitSampling(50)
    }
    // 波形断言：取最新生成的 VCD（allocateWorkspace 可能加 _N 后缀）
    val dirs = new java.io.File("simWorkspace").listFiles().filter(d => d.isDirectory && d.getName.startsWith("BitMapSimEnv"))
    val vcd = dirs.map(d => new java.io.File(d, "test/wave.vcd")).filter(_.exists()).maxBy(_.lastModified())
    val lines = scala.io.Source.fromFile(vcd).getLines().toList
    def codeOf(name: String): String =
      lines.find(l => l.startsWith("$var") && l.split(" ")(4) == name).map(_.split(" ")(3)).get
    val payCode = codeOf("avail_payload"); val rdCode = codeOf("ram0_rdata_payload")
    val doneCode = codeOf("init_done"); val avCode = codeOf("avail_valid")
    var t = 0L; var initDoneAt = -1L; var initialX = false
    var xAfter = List[String]()
    for (l <- lines) {
      if (l.startsWith("#")) t = l.substring(1).toLong
      else if (l.startsWith("b")) {
        val sp = l.indexOf(' '); val v = l.substring(1, sp); val c = l.substring(sp + 1)
        val hasXZ = v.exists(ch => ch == 'x' || ch == 'z')
        if (t == 0 && c == payCode && hasXZ) initialX = true
        if (initDoneAt >= 0 && t > initDoneAt && (c == payCode || c == rdCode) && hasXZ) xAfter ::= s"$t $c=$v"
      } else if (l.length >= 2 && "01xz".contains(l(0))) {
        val v = l(0); val c = l.substring(1)
        if (c == doneCode && v == '1' && initDoneAt < 0) initDoneAt = t
        if (initDoneAt >= 0 && t > initDoneAt && c == avCode && (v == 'x' || v == 'z')) xAfter ::= s"$t avail_valid=$v"
      }
    }
    def chk(cond: Boolean, msg: String): Unit = if (!cond) { println("[FAIL] " + msg); throw new AssertionError(msg) }
    chk(initialX, s"init 前 avail_payload 应为 X（4 态），VCD=${vcd.getPath}")
    chk(initDoneAt > 0, "VCD 中应观察到 init_done 置位")
    chk(xAfter.isEmpty, s"init_done(@$initDoneAt) 后不应有 X/Z：${xAfter.take(5).mkString("; ")}")
    println(s"[xstate] init 前 X 存在，init_done@$initDoneAt 后无 X/Z（VCD 波形断言）")
  }

  /** 违约负例：同 entry 背靠背重发（不待 release）。第二轮 ptr0 到达时 entry0 仍 resident（首轮 16 笔未输出完）
    * →命中 buffer 置位，随后轮换拍清零抹掉（depth≥3 契约外自然清 0）；即使走 RAM 亦被 clr 写 0 抹掉。
    * 预期：第二轮丢 bit → 头阻塞停输出，got<32（记录违约后果，验证 spec 契约边界必要性）。
    * 修正计划：原片段顺序双轮全量重发天然间隔 ≥depth×W 拍，clr 早已完成，实际不构成违约。 */
  test("contract violation early reuse") {
    dualCompiled.doSim { dut =>
      SimTimeout(200000) // 20000 周期
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon(expectOrder = false)); fork(dut.releaseMon())
      for (i <- 0 until 16) dut.sendCmpl(i) // 首轮 entry0
      for (i <- 0 until 16) dut.sendCmpl(i) // 立即复用（违约：不待 release）
      dut.clockDomain.waitSampling(4096)
      println(s"[violation] 违约早复用：got=${dut.got.size}/32，released=${dut.released.sum}（预期丢 bit 停输出）")
      dut.check(dut.got.size < 32, s"契约违例早复用应暴露丢 bit（第二轮无法全输出）, got ${dut.got.size}")
    }
  }

  /** DE parked 边界：depth=2 单 RAM——轮换后 incoming 地址回绕==旧地址，16 轮信用闭环复用验证 wrap/缓冲清装正确。 */
  test("depth2 single credit reuse") {
    depth2Single.doSim { dut =>
      SimTimeout(100000)
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      runCreditLoop(dut, (0 until 64).map(_ % 4))
      dut.clockDomain.waitSampling(4096)
      dut.check(dut.got.size == 64, s"depth=2 单 RAM 16 轮复用应输出 64, got ${dut.got.size}")
      dut.check(dut.released.sum == 64, s"release 累计应==64, got ${dut.released.sum}")
    }
  }

  /** DE parked 边界：depth=2 双 RAM+dump——clr_full 阈值=1 瞬态反压 + 并发 dump 查询无丢。 */
  test("depth2 dual dump credit reuse") {
    depth2Dual.doSim { dut =>
      SimTimeout(100000)
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val fired = mutable.ArrayBuffer[Int]()
      val rsp = mutable.ArrayBuffer[Boolean]()
      fork {
        while (true) {
          dut.clockDomain.waitSampling()
          if (dut.io.dumpRsp.valid.toBoolean) rsp += dut.io.dumpRsp.payload.toBoolean
        }
      }
      fork {
        for (k <- 0 until 128) {
          val q = simRandom.nextInt(4)
          dut.io.dump.payload #= q
          dut.io.dump.valid #= true
          dut.clockDomain.waitSamplingWhere(dut.io.dump.ready.toBoolean)
          fired += q
        }
        dut.io.dump.valid #= false
      }
      runCreditLoop(dut, (0 until 64).map(_ % 4))
      dut.clockDomain.waitSampling(4096)
      dut.check(dut.got.size == 64, s"depth=2 双 RAM 16 轮复用应输出 64, got ${dut.got.size}")
      dut.check(rsp.size == fired.size, s"depth=2 dump 响应无丢: ${rsp.size}/${fired.size}")
      for (i <- rsp.indices) {
        if (rsp(i)) dut.check(dut.sent.contains(fired(i)), s"dump 虚假 1: ptr ${fired(i)}")
      }
    }
  }

  /** DE parked 边界：W=2 depth=3（非 2 幂显式回绕）——小 W fetch 窗口内凑满整 entry 早轮换，8 轮乱序信用闭环。 */
  test("smallW depth3 dual credit reuse") {
    smallWCompiled.doSim { dut =>
      SimTimeout(100000)
      dut.init(); dut.clockDomain.forkStimulus(10); dut.clockDomain.waitSampling(20)
      dut.waitInit()
      fork(dut.availMon()); fork(dut.releaseMon())
      val order = (0 until 8).flatMap(_ => simRandom.shuffle((0 until 6).toList))
      runCreditLoop(dut, order)
      dut.clockDomain.waitSampling(4096)
      dut.check(dut.got.size == 48, s"W=2 depth=3 8 轮乱序复用应输出 48, got ${dut.got.size}")
      dut.check(dut.released.sum == 48, s"release 累计应==48, got ${dut.released.sum}")
    }
  }
}