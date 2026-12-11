package libext.fifo

import spinal.core._
import spinal.core.sim._
import spinal.lib._

import java.io.{File, PrintWriter}
import scala.collection.mutable

/**
 * StreamLifo 仿真环境（黑盒范式：不读 DUT 源码，接口契约来自 doc/design/StreamLifo.md §2/§6；
 * 构造签名已经编译器反馈核实 A-DV1：StreamLifo(dataType: HardType[T], depth: Int, readLatency: Int)，
 * DV 实例化取 dataType = UInt(16 bits)，payload 账本用 Int）。
 *
 * 职责：init/驱动/逐拍 checker/参考模型/覆盖率账本/日志。
 * 时序语义依据 spinal-sim-reference §14（已源码核实）：
 *  - onSamplings 唤醒读「沿前一致快照」，fire = valid && ready 在 Scala 层计算（禁读 .fire）
 *  - 线程内 #= 缓冲写入，下一时钟沿才被采样
 *  - 阻塞驱动 waitSamplingWhere(ready) 返回即 fire 沿 → 立即拉低 valid（防末笔重采）
 *
 * 参考模型（线性化，设计文档 §2.3/§4.3）：
 *  - push fire → 元素入参考栈顶
 *  - cmd fire（线性化点）→ 弹出当前栈顶作为期望值，入 (值, 到期拍=cycle+N) 有序队列
 *  - 同拍双 fire：先 cmd 后 push（pop 拿旧顶，push 成新顶，occ 净 0）
 *  - rsp 仅在 valid 拍读 payload（设计 §8：!valid 期间 payload 未定义/X）
 */
class StreamLifoSimEnv(depth: Int, readLatency: Int)
    extends StreamLifo(StreamLifoConfig(UInt(16 bits), depth, readLatency)) {

  // 对外别名（构造参数非 val，避免与 DUT 内部同名成员冲突；test 侧读配置参数用）
  val envDepth: Int = depth
  val envReadLatency: Int = readLatency

  // ---------------- 日志（控制台+文件双输出，逐行 flush，断言先落盘再抛出） ----------------
  private var logWriter: PrintWriter = null
  private var caseName: String = "unnamed"

  def log(msg: String): Unit = {
    val line = f"[t=${simTime()}%10d][$caseName] $msg"
    println(line)
    if (logWriter != null) { logWriter.println(line); logWriter.flush() }
  }

  def check(cond: Boolean, msg: => String): Unit = {
    if (!cond) {
      log("[ASSERT-FAIL] " + msg)
      throw new AssertionError(msg)
    }
  }

  // ---------------- 参考模型与账本 ----------------
  val refStack = mutable.ArrayBuffer[Int]()          // 抽象栈（线性化序）
  val pending  = mutable.Queue[(Int, Int)]()         // (期望值, 到期拍) 按 cmd fire 序
  var cycle = 0                                      // 采样沿计数（checker 域，单调）

  var totalPushFire = 0
  var totalCmdFire  = 0
  var totalRsp      = 0
  var reuseCnt      = 0                              // CV-reuse：同拍双 fire
  var rstInflightCnt = 0                             // CV-rst-inflight：复位时刻在途>0
  var latChecked    = 0                              // CV-lat：逐笔延迟+值断言通过数

  // 复位废弃记账（T-D6）：finish 守恒按「自上次复位以来」的增量核算——doReset 废弃的在途 cmd
  // 其 push fire 计入旧账本，复位后旧累计存入 *Base 基线（resetModel 即快照基线）
  var pushBase = 0
  var cmdBase  = 0
  var rspBase  = 0

  // vsc CoverGroup（计划 §5；init 时新建，report 在 finish 落盘）
  var cg: StreamLifoCg = null

  // CV-occ bins: "0","1","mid","depth-1","depth"
  val occBins = mutable.Map[String, Int]()
  // CV-fire cross: (occClass, pushFire, cmdFire)，illegal=(empty,·,1)/(full,1,·) 由断言兜底
  val fireCross = mutable.Map[(String, Boolean, Boolean), Int]()
  // CV-inflight: push fire 时刻在途 cmd 数（含同拍 cmd，S1 窗口语义）
  val inflightBins = mutable.Map[Int, Int]()

  private def bump[K](m: mutable.Map[K, Int], k: K): Unit = m(k) = m.getOrElse(k, 0) + 1

  // ---------------- 逐拍 checker（输出侧/端口 fire 采样，不采激励期望值） ----------------
  def installChecker(): Unit = {
    clockDomain.onSamplings {
      cycle += 1
      val pushValid = io.push.valid.toBoolean
      val pushReady = io.push.ready.toBoolean
      val cmdValid  = io.popCmd.valid.toBoolean
      val cmdReady  = io.popCmd.ready.toBoolean
      val rspValid  = io.popRsp.valid.toBoolean
      val occ       = io.occupancy.toInt
      val pushFire  = pushValid && pushReady
      val cmdFire   = cmdValid && cmdReady

      // TP-6.2 占用账本（occ 读沿前值 == 此前累计 fire 差）
      check(occ == refStack.size, s"cycle$cycle occupancy 账本失配: dut=$occ model=${refStack.size}")
      // TP-1.2/2.2 当拍反压语义（spec R1/R2「当拍」，设计 C5）
      check(pushReady == (occ < depth), s"cycle$cycle push.ready 当拍语义违例: occ=$occ ready=$pushReady")
      check(cmdReady == (occ > 0), s"cycle$cycle cmd.ready 当拍语义违例: occ=$occ ready=$cmdReady")
      // illegal fire（与 CV-fire illegal bins 双保险）
      check(!(pushFire && occ == depth), s"cycle$cycle illegal: 满拍 push fire")
      check(!(cmdFire && occ == 0), s"cycle$cycle illegal: 空拍 cmd fire")

      // TP-2.3 精确延迟 + TP-2.1 保序 + 值比对（仅 valid 拍读 payload，A-DV7）
      if (rspValid) {
        check(pending.nonEmpty, s"cycle$cycle 虚假 rsp（无在途 cmd）")
        val (expVal, due) = pending.head
        check(cycle == due, s"cycle$cycle rsp 延迟失配: 到期拍=$due 实际=$cycle (N=$readLatency)")
        val got = io.popRsp.payload.toInt
        check(got == expVal, s"cycle$cycle rsp 数据失配: exp=0x${expVal.toHexString} got=0x${got.toHexString}")
        pending.dequeue()
        totalRsp += 1
        latChecked += 1
      } else {
        check(pending.isEmpty || pending.head._2 != cycle,
          s"cycle$cycle rsp 缺失: 到期拍=${pending.head._2} 但 valid=0")
      }

      // 模型推进：先 cmd（线性化点弹旧顶）后 push（新顶）——同拍槽复用 S1 语义
      if (cmdFire) {
        val exp = refStack.remove(refStack.size - 1)
        pending.enqueue((exp, cycle + readLatency))
        totalCmdFire += 1
      }
      if (pushFire) {
        refStack += io.push.payload.toInt
        totalPushFire += 1
        bump(inflightBins, pending.size) // 含同拍 cmd（S1：push 与在途读同地址）
      }
      if (pushFire && cmdFire) reuseCnt += 1

      // 覆盖率采样（vsc CoverGroup + Scala 账本双轨）
      val occClass = if (occ == 0) 0 else if (occ == depth) 2 else 1
      if (cg != null) {
        // 全部断言之后才 sample；illegal 组合先行被 check 拦截，illegalFilters 为双保险
        cg.sample(LifoCycleTx(occClass, occ, if (pushFire) 1 else 0, if (cmdFire) 1 else 0,
          pending.size, if (rspValid) 1 else 0))
      }
      bump(fireCross, (if (occ == 0) "empty" else if (occ == depth) "full" else "mid", pushFire, cmdFire))
      val occBin =
        if (occ == 0) "0" else if (occ == 1) "1"
        else if (occ == depth) "depth" else if (occ == depth - 1) "depth-1"
        else "mid"
      bump(occBins, occBin)
    }
  }

  // ---------------- 驱动（写入下一沿被采样；阻塞 helper 返回即 fire 沿） ----------------
  def driveIdle(): Unit = {
    io.push.valid #= false
    io.popCmd.valid #= false
  }

  /** 拍级精确激励：两端口同一 wake 写入 → 同一沿被采样（同拍双 fire 用）。调用后唤醒于采样沿；
   *  返回本沿 fire 实况（唤醒后读 ready = 沿前快照，即 DUT 本沿所见，§14 无竞争）。 */
  def driveCycle(pushVal: Option[Int], cmd: Boolean): (Boolean, Boolean) = {
    pushVal match {
      case Some(v) => io.push.payload #= v; io.push.valid #= true
      case None    => io.push.valid #= false
    }
    io.popCmd.valid #= cmd
    clockDomain.waitSampling()
    (pushVal.isDefined && io.push.ready.toBoolean, cmd && io.popCmd.ready.toBoolean)
  }

  /** 阻塞压入一笔（fire 沿返回，立即拉低 valid；同时清 cmd.valid 防残留） */
  def pushOne(v: Int): Unit = {
    io.popCmd.valid #= false
    io.push.payload #= v
    io.push.valid #= true
    clockDomain.waitSamplingWhere(io.push.ready.toBoolean)
    io.push.valid #= false
  }

  /** 阻塞弹出一笔命令（fire 沿返回；同时清 push.valid 防残留） */
  def cmdOne(): Unit = {
    io.push.valid #= false
    io.popCmd.valid #= true
    clockDomain.waitSamplingWhere(io.popCmd.ready.toBoolean)
    io.popCmd.valid #= false
  }

  def pushN(n: Int, base: Int): Unit = for (i <- 0 until n) pushOne(base + i)
  def cmdN(n: Int): Unit = for (_ <- 0 until n) cmdOne()

  /** T-R1 约束随机 soak：每拍 stim.randomize（求解在驱动线程，不进 checker 回调），
   *  epoch（64–256 拍，simRandom 定长）边界独占切换五档占空比谱；ops 按 fire 计数
   *（唤醒后沿前快照判 ready，§14 无竞争）。递增序号每拍 10% 概率覆盖 corner 字段（Scala 侧，非约束域）。 */
  def randomSoak(ops: Int, stim: StreamLifoStim): Unit = {
    val bandNames = Seq("c_idle", "c_mix", "c_full", "c_push", "c_cmd")
    var doneOps = 0
    var epochLeft = 0
    var seq = 0
    while (doneOps < ops) {
      if (epochLeft <= 0) {
        stim.setBand(bandNames(simRandom.nextInt(bandNames.size)))
        epochLeft = 64 + simRandom.nextInt(192)
      }
      assert(stim.randomize(), "stim.randomize UNSAT")
      seq += 1
      val pushWanted = stim.pushEn.value == 1
      val cmdWanted  = stim.cmdEn.value == 1
      val v = if (simRandom.nextInt(10) == 0) (seq & 0xFFFF) else stim.payload.value.toInt
      val (pf, cf) = driveCycle(if (pushWanted) Some(v) else None, cmdWanted)
      if (pf) doneOps += 1
      if (cf) doneOps += 1
      epochLeft -= 1
    }
    log(s"randomSoak done: ops=$ops cycles=$cycle pushFire=$totalPushFire cmdFire=$totalCmdFire")
  }

  /** 对齐到 occ==k 的沿前快照（用于边界断言前消除 fire 沿滞后） */
  def waitOcc(k: Int): Unit = clockDomain.waitSamplingWhere(io.occupancy.toInt == k)

  // ---------------- 复位 ----------------
  /** 复位对账：模型清零 + 守恒账本基线快照（废弃在途不污染增量守恒） */
  def resetModel(): Unit = {
    refStack.clear(); pending.clear()
    pushBase = totalPushFire; cmdBase = totalCmdFire; rspBase = totalRsp
  }

  def doReset(holdCycles: Int = 5): Unit = {
    if (pending.nonEmpty) rstInflightCnt += 1
    log(s"doReset: 在途=${pending.size} occ=${refStack.size} hold=$holdCycles")
    driveIdle()
    clockDomain.assertReset()
    clockDomain.waitRisingEdge(holdCycles) // 复位期 waitSampling 被门控，用原始沿
    clockDomain.deassertReset()
    resetModel()
    clockDomain.waitSampling(2)
  }

  /** TP-6.1 复位后四态断言 */
  def checkResetState(): Unit = {
    check(io.occupancy.toInt == 0, "复位后 occupancy != 0")
    check(!io.popCmd.ready.toBoolean, "复位后 cmd.ready != 0")
    check(io.push.ready.toBoolean, "复位后 push.ready != 1")
    check(!io.popRsp.valid.toBoolean, "复位后 rsp.valid != 0")
    log("复位态检查通过 (TP-6.1)")
  }

  // ---------------- init / finish ----------------
  def init(name: String, timeoutCycles: Int = 100000): Unit = {
    caseName = name
    val dir = new File("simWorkspace/logs"); dir.mkdirs()
    logWriter = new PrintWriter(new File(dir, s"StreamLifo_$name.log"))
    log(s"init: depth=$depth readLatency=$readLatency")
    cg = new StreamLifoCg(depth, readLatency)
    clockDomain.forkStimulus(10)
    driveIdle()
    // 周期计超时兜底（SimTimeout 参数是时间单位非周期数，故用 fork+waitSampling(n)）
    fork {
      clockDomain.waitSampling(timeoutCycles)
      log(s"[WATCHDOG] $timeoutCycles 周期超时")
      simFailure(s"watchdog timeout: $timeoutCycles cycles")
    }
    clockDomain.waitSampling() // 跳过 forkStimulus 默认 16 周期复位
    installChecker()
    checkResetState()
  }

  def dumpCoverage(): Unit = {
    log(s"CV-occ bins: ${occBins.toSeq.sortBy(_._1).map { case (k, v) => s"$k=$v" }.mkString(" ")}")
    log(s"CV-fire cross: ${fireCross.toSeq.sortBy(_._1.toString).map { case (k, v) => s"$k=$v" }.mkString(" ")}")
    log(s"CV-inflight bins: ${inflightBins.toSeq.sortBy(_._1).map { case (k, v) => s"$k=$v" }.mkString(" ")}")
    log(s"CV-lat=$latChecked/$totalRsp CV-reuse=$reuseCnt CV-wrap(ops)=${totalPushFire + totalCmdFire} CV-rst-inflight=$rstInflightCnt")
  }

  /** 终检：排空在途 + 多重集守恒 + 覆盖率 dump + 关日志 */
  def finish(): Unit = {
    driveIdle()
    clockDomain.waitSampling(readLatency + 4)
    check(pending.isEmpty, s"finish: 在途 rsp 未排空: ${pending.size}")
    check(io.occupancy.toInt == refStack.size, "finish: occupancy 与模型失配")
    check(totalPushFire - pushBase == totalRsp - rspBase + refStack.size,
      s"finish: 多重集守恒违例 Δpush=${totalPushFire - pushBase} Δrsp=${totalRsp - rspBase} 残余=${refStack.size}")
    check(totalCmdFire - cmdBase == totalRsp - rspBase,
      s"finish: cmd/rsp 一一对应违例 Δcmd=${totalCmdFire - cmdBase} Δrsp=${totalRsp - rspBase}")
    dumpCoverage()
    if (cg != null) {
      log(cg.report)
      log(s"vsc CV coverage=${cg.getCoverage}% goalReached=${cg.goalReached}")
    }
    log(s"finish: pushFire=$totalPushFire cmdFire=$totalCmdFire rsp=$totalRsp 残余=${refStack.size} cycles=$cycle")
    if (logWriter != null) { logWriter.flush(); logWriter.close(); logWriter = null }
  }
}