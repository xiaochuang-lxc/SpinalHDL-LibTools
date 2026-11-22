package libext.streamExt

import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.sim._

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

/**
 * 仿真日志器：控制台 + 逐 case 文件双输出（失败日志是除波形外的重要定位手段）
 * 每个 testcase 独立文件 simWorkspace/logs/<caseName>.log；逐行 flush，确保崩溃/断言失败前的上下文已落盘。
 * SpinalSim 线程为协作式调度（同一时刻仅一个线程执行），写入天然串行，无需加锁。
 */
class SimLogger(caseName: String, dir: String = "simWorkspace/logs") {
  private val file = new java.io.File(dir, caseName + ".log")
  if (file.getParentFile != null) file.getParentFile.mkdirs()
  private val writer = new java.io.PrintWriter(new java.io.FileWriter(file, false))
  /** 记录一行（带仿真时间），同时输出控制台与文件 */
  def log(msg: String): Unit = {
    val line = f"[t=${simTime()}%9d] $msg"
    println(line)
    writer.println(line)
    writer.flush()
  }
  def close(): Unit = { writer.flush(); writer.close() }
}

/**
 * 文件级日志入口（每 testcase 独立进程、单 env，全局 logger 安全）。
 * check：断言失败时先将上下文写入日志文件再抛出，保证失败信息不随进程丢失。
 */
private object SimLog {
  var logger: SimLogger = _
  def log(msg: String): Unit = if (logger != null) logger.log(msg)
  def check(cond: Boolean, msg: => String): Unit = {
    if (!cond) { log("[ASSERT-FAIL] " + msg); assert(false, msg) }
  }
}

/**
 * 仿真引导 trait：统一复位/初始化/启动流程（须混入 Component 子类，在 doSim 内调用）
 * 顺序：initLog（建逐 case 日志）→ SimTimeout 防挂死 → forkStimulus → init → 跳过复位 → start
 */
trait WrrSimBoot { self: Component =>
  def init(): Unit
  def start(): Unit
  /** 初始化逐 case 日志（必须在 start 之前调用） */
  def initLog(caseName: String): Unit = {
    SimLog.logger = new SimLogger(caseName)
    SimLog.log(s"===== testcase $caseName 启动 =====")
  }
  def boot(caseName: String, timeoutCycles: Int = 200000): Unit = {
    initLog(caseName)
    SimTimeout(10L * timeoutCycles)
    clockDomain.forkStimulus(10)
    init()
    clockDomain.waitSampling(10)
    start()
  }
  /** 结束日志（正常完成时调用；断言失败已逐行 flush，无需此调用亦保留上下文） */
  def finishLog(): Unit = if (SimLog.logger != null) { SimLog.log("===== testcase 结束 ====="); SimLog.logger.close() }
}

/**
 * 字节粒度 WRR 调度器仿真载荷
 *
 * 每拍/每分片携带 portId（来源端口）、seq（端口内包序号）、length（整包字节长）。
 * Stream 场景 length 每拍有效；Fragment 场景 length 仅尾拍有效（非尾拍驱动垃圾值以验证尾拍采样）。
 *
 * @param config   调度配置（决定 portId/length 位宽）
 * @param seqWidth 包序号位宽（须覆盖单端口最大发包数）
 */
class WrrPayload(config: ByteWrrConfig, seqWidth: Int) extends Bundle {
  val portId = UInt(log2Up(config.portNumber) bits)
  val seq    = UInt(seqWidth bits)
  val length = UInt(config.lengthWidth bits)
}

/**
 * 账本软件参考模型（逐拍复刻 doc/byte_wrr.md 状态机）
 *
 * 与 DUT ByteWrrCore 同口径：全部读「拍初状态」、同沿写回。
 *  - combinational(valid)：由当前 credit/loaded/hasCredit 算 need_refill 与 eligible（组合，拍初）
 *  - advance(valid,fire,len,cfg)：算次态并提交（fire=结算事件，Stream=fire / Fragment=lastFire）
 *
 * 仿真侧用法（见 §14.5）：同一 wake 读沿前一致快照 → 先比对模型当前态与 DUT 寄存器 →
 * combinational 比对 need_refill/eligible → advance 得次态 → 下一 wake 再比对。
 */
class WrrLedgerModel(config: ByteWrrConfig) {
  import config._

  val credit    = Array.fill(portNumber)(0)
  val loaded    = Array.fill(portNumber)(false)
  val hasCredit = Array.fill(portNumber)(false)
  var needRefill = false
  val eligible  = Array.fill(portNumber)(false)

  /** 组合逻辑：need_refill 用原始 valid；所有有效通道均已领取且余额非正时充值 */
  def combinational(valid: Array[Boolean]): Unit = {
    val active = (0 until portNumber).exists(i => valid(i) && (hasCredit(i) || !loaded(i)))
    needRefill = valid.exists(identity) && !active
    for (i <- 0 until portNumber) eligible(i) = needRefill || !loaded(i) || hasCredit(i)
  }

  /** 次态计算并提交：结算加 Q（首次领取）扣 length；真空闲钳位 min(credit,0)；loaded 显式优先级 fire>refill */
  def advance(valid: Array[Boolean], fire: Array[Boolean], len: Array[Int], cfg: Array[Int]): Unit = {
    val nc = new Array[Int](portNumber)
    val nl = new Array[Boolean](portNumber)
    val nh = new Array[Boolean](portNumber)
    for (i <- 0 until portNumber) {
      val takeQuota = needRefill || !loaded(i)
      nc(i) =
        if (fire(i)) credit(i) + (if (takeQuota) cfg(i) else 0) - len(i)
        else if (!valid(i)) scala.math.min(credit(i), 0)
        else credit(i)
      nh(i) = nc(i) > 0
      nl(i) = if (fire(i)) true else if (needRefill) false else loaded(i)
    }
    for (i <- 0 until portNumber) {
      credit(i) = nc(i); loaded(i) = nl(i); hasCredit(i) = nh(i)
    }
    // 范围不变式（doc「位宽」节）：credit ∈ [-MAX_PACKET_BYTES, qMax]，逐拍校验
    for (i <- 0 until portNumber) {
      SimLog.check(credit(i) >= -maxPacketBytes && credit(i) <= qMax,
        s"[model] credit[$i]=${credit(i)} 越界 [-$maxPacketBytes, $qMax]")
    }
  }
}

/**
 * Stream 场景仿真环境（每报文占一拍）
 *
 * 继承 DUT，在 test 侧暴露账本内部信号（simPublic，main 保持纯净，见 skill §15）。
 * 提供：队列驱动（可背对背/随机间隙）、随机反压、cfg 驱动、per-port 保序记分板、
 * 字节计数、白盒逐拍账本比对、输出稳定性断言。
 */
class StreamByteWrrSimEnv(config: ByteWrrConfig, seqWidth: Int = 16)
    extends StreamByteWrr[WrrPayload](config, new WrrPayload(config, seqWidth), (p: WrrPayload) => p.length) with WrrSimBoot {

  /*** test 侧暴露账本寄存器与组合信号（白盒比对用） ***/
  core.credit.foreach(_.simPublic())
  core.has_credit.foreach(_.simPublic())
  core.round_loaded.foreach(_.simPublic())
  core.need_refill.simPublic()
  core.eligible.foreach(_.simPublic())

  import config._

  val portNum = portNumber // 供测试访问通道数

  /*** 激励/检查状态 ***/
  val inQueue   = Array.fill(portNumber)(mutable.Queue[(Int, Int)]()) // (seq, length)
  val nextSeq   = Array.fill(portNumber)(0)                           // 每端口期望下一输出 seq（仅输出监视维护，无跨线程竞争）
  val inCnt     = Array.fill(portNumber)(0L)                          // 每端口输入 fire 计数
  val outCnt    = Array.fill(portNumber)(0L)                          // 每端口输出 fire 计数
  val inBytes   = Array.fill(portNumber)(0L)
  val outBytes  = Array.fill(portNumber)(0L)
  val cfgVal    = Array.fill(portNumber)(maxPacketBytes)              // 当前驱动 cfg
  val outPortSeq = ArrayBuffer[Int]()                                 // 输出 portId 序列（交替检查）
  var outFireCount = 0L
  var driveFactor = 1.0f                                              // 每拍呈现 valid 概率（1=背对背）
  var readyFactor = 1.0f                                              // 下游 ready 概率（1=无反压）

  /** 初始化所有输入信号（forkStimulus 之后调用） */
  def init(): Unit = {
    for (i <- 0 until portNumber) {
      io.port_in(i).valid #= false
      io.port_in(i).payload.portId #= 0
      io.port_in(i).payload.seq #= 0
      io.port_in(i).payload.length #= 0
      io.credit_cfg(i) #= cfgVal(i)
    }
    io.port_out.ready #= true
    SimLog.log(s"[init] portNumber=$portNumber qMax=$qMax maxPacket=$maxPacketBytes creditWidth=$creditWidth")
  }

  /** 入队一个待发包 */
  def pushPacket(i: Int, seq: Int, length: Int): Unit = {
    require(length >= 1 && length <= maxPacketBytes, s"length $length out of [1,$maxPacketBytes]")
    inQueue(i).enqueue((seq, length))
  }

  /** 运行中更新某路 cfg（下一沿生效，领取时采样当时有效值） */
  def setCfg(i: Int, v: Int): Unit = {
    require(v >= maxPacketBytes && v <= qMax, s"cfg $v out of [$maxPacketBytes,$qMax]")
    cfgVal(i) = v
    io.credit_cfg(i) #= v
    SimLog.log(s"[cfg] port $i := $v")
  }

  def waitCycles(n: Int): Unit = clockDomain.waitSampling(n)

  /** 启动全部驱动/监视/检查线程 */
  def start(): Unit = {
    forkInputDrivers()
    forkReadyDriver()
    forkOutputMonitor()
    forkLedgerChecker()
    new SimStreamAssert(io.port_out, clockDomain) // 输出反压期间 valid/payload 保持
  }

  /** 每端口输入驱动：队列非空按 driveFactor 呈现，握手成功记期望；背对背无气泡 */
  private def forkInputDrivers(): Unit = {
    for (i <- 0 until portNumber) {
      fork {
        while (true) {
          if (inQueue(i).nonEmpty && simRandom.nextFloat() < driveFactor) {
            val (s, l) = inQueue(i).dequeue()
            io.port_in(i).payload.portId #= i
            io.port_in(i).payload.seq #= s
            io.port_in(i).payload.length #= l
            io.port_in(i).valid #= true
            clockDomain.waitSamplingWhere(io.port_in(i).ready.toBoolean) // 保持 valid/payload 直到握手
            inCnt(i) += 1
            inBytes(i) += l
            SimLog.log(s"[in] port $i seq $s len $l")
          } else {
            io.port_in(i).valid #= false
            clockDomain.waitSampling()
          }
        }
      }
    }
  }

  private def forkReadyDriver(): Unit = fork {
    while (true) {
      io.port_out.ready #= (simRandom.nextFloat() < readyFactor)
      clockDomain.waitSampling()
    }
  }

  /** 输出监视：per-port 保序/完整性比对 + 字节计数 + portId 序列记录 */
  private def forkOutputMonitor(): Unit = fork {
    while (true) {
      clockDomain.waitSampling()
      if (io.port_out.valid.toBoolean && io.port_out.ready.toBoolean) {
        val pid = io.port_out.payload.portId.toInt
        val s   = io.port_out.payload.seq.toInt
        val l   = io.port_out.payload.length.toInt
        SimLog.check(s == nextSeq(pid), s"[out] port $pid 保序失败：期望 seq ${nextSeq(pid)} 实得 $s（重复/乱序）")
        nextSeq(pid) += 1
        outCnt(pid) += 1
        outBytes(pid) += l
        outPortSeq += pid
        outFireCount += 1
        SimLog.log(s"[out] port $pid seq $s len $l")
      }
    }
  }

  /** 白盒逐拍账本比对（§14.5）：寄存器次态比对 + 组合 need_refill/eligible 比对 + 范围不变式 */
  private def forkLedgerChecker(): Unit = fork {
    val model = new WrrLedgerModel(config)
    var cyc = 0
    while (true) {
      clockDomain.waitSampling()
      cyc += 1
      val valid = Array.tabulate(portNumber)(i => io.port_in(i).valid.toBoolean)
      val fire  = Array.tabulate(portNumber)(i => io.port_in(i).valid.toBoolean && io.port_in(i).ready.toBoolean)
      val len   = Array.tabulate(portNumber)(i => io.port_in(i).payload.length.toInt)
      val cfgS  = Array.tabulate(portNumber)(i => io.credit_cfg(i).toInt)
      // 模型当前态（上一沿次态）== DUT 寄存器（本沿前 == 上一沿后）
      for (i <- 0 until portNumber) {
        SimLog.check(model.credit(i) == core.credit(i).toBigInt.toInt,
          s"[ledger] credit[$i] 模型=${model.credit(i)} DUT=${core.credit(i).toBigInt.toInt}")
        SimLog.check(model.loaded(i) == core.round_loaded(i).toBoolean,
          s"[ledger] round_loaded[$i] 模型=${model.loaded(i)} DUT=${core.round_loaded(i).toBoolean}")
        SimLog.check(model.hasCredit(i) == core.has_credit(i).toBoolean,
          s"[ledger] has_credit[$i] 模型=${model.hasCredit(i)} DUT=${core.has_credit(i).toBoolean}")
      }
      // 组合信号比对（拍初状态算得）
      model.combinational(valid)
      SimLog.check(model.needRefill == core.need_refill.toBoolean,
        s"[ledger] need_refill 模型=${model.needRefill} DUT=${core.need_refill.toBoolean}")
      for (i <- 0 until portNumber) {
        SimLog.check(model.eligible(i) == core.eligible(i).toBoolean,
          s"[ledger] eligible[$i] 模型=${model.eligible(i)} DUT=${core.eligible(i).toBoolean}")
      }
      // 注：need_refill 并非普遍单拍脉冲——单端口饱和且 Q=len 时，唯一有效端口每拍 fire（loaded 恒 1、
      // credit 恒 0）会使 need_refill 持续为 1，此为状态机正确行为（无死锁）；其值已由上方逐拍比对覆盖
      model.advance(valid, fire, len, cfgS)
      if (cyc % 2000 == 0) SimLog.log(s"[ledger] cyc=$cyc refill=${model.needRefill} credit=[${model.credit.mkString(",")}] loaded=[${model.loaded.mkString(",")}] hasCr=[${model.hasCredit.mkString(",")}] elig=[${model.eligible.mkString(",")}]")
    }
  }

  /** T1 复位初值检查：credit=0/has_credit=F/round_loaded=F，无 valid 时 need_refill=0、eligible 全 1 */
  def checkResetState(): Unit = {
    for (i <- 0 until portNumber) {
      SimLog.check(core.credit(i).toBigInt.toInt == 0, s"credit[$i] 复位非 0")
      SimLog.check(!core.has_credit(i).toBoolean, s"has_credit[$i] 复位非 False")
      SimLog.check(!core.round_loaded(i).toBoolean, s"round_loaded[$i] 复位非 False")
      SimLog.check(core.eligible(i).toBoolean, s"eligible[$i] 复位应为 True（~loaded）")
    }
    SimLog.check(!core.need_refill.toBoolean, "无 valid 时 need_refill 应为 0")
  }

  /** T2 单端口独占检查：仅 active 端口有输出字节 */
  def checkOnlyPortActive(active: Int): Unit = {
    for (i <- 0 until portNumber) if (i != active) SimLog.check(outBytes(i) == 0, s"空闲 port $i 不应有输出")
    SimLog.check(outBytes(active) > 0, s"port $active 应有输出")
  }

  /** 终检：所有输入包均已被输出消费（无丢失） */
  def checkAllConsumed(): Unit = {
    // 排空 pipe 与在途包：停止呈现新包、下游全收，等待若干拍后比对输入/输出计数（避免同沿竞争与在途误报）
    driveFactor = 0.0f; readyFactor = 1.0f
    clockDomain.waitSampling(200)
    for (i <- 0 until portNumber) {
      SimLog.check(outCnt(i) == inCnt(i), s"[score] port $i 丢失：输入 fire ${inCnt(i)} 输出 ${outCnt(i)}")
    }
  }

  /** 汇总日志：各端口输入/输出字节、份额、剩余未消费包数（供定位公平性/完整性问题） */
  def logSummary(): Unit = {
    val total = outBytes.sum.toDouble
    SimLog.log(s"[summary] outFireCount=$outFireCount totalOutBytes=${outBytes.sum}")
    for (i <- 0 until portNumber) {
      val share = if (total > 0) outBytes(i) / total else 0.0
      SimLog.log(f"[summary] port $i: inBytes=${inBytes(i)} outBytes=${outBytes(i)} share=$share%.4f cfg=${cfgVal(i)} inCnt=${inCnt(i)} outCnt=${outCnt(i)}")
    }
  }

  def checkFairness(tol: Double): Unit = {
    val total = outBytes.sum.toDouble
    SimLog.check(total > 0, "[fair] 无输出字节")
    val sumCfg = cfgVal.map(_.toDouble).sum
    for (i <- 0 until portNumber) {
      val share = outBytes(i) / total
      val exp   = cfgVal(i) / sumCfg
      SimLog.check(scala.math.abs(share - exp) < tol,
        f"[fair] port $i 字节份额 $share%.4f 偏离期望 $exp%.4f 超容差 $tol%.4f (outBytes=${outBytes(i)})")
    }
  }

  /** 两端口输出字节配比检查：outBytes(a)/outBytes(b) ≈ ratio（须满压力稳态窗口内测量） */
  def checkByteRatio(a: Int, b: Int, ratio: Double, tol: Double): Unit = {
    SimLog.check(outBytes(b) > 0, s"[ratio] port $b 无输出字节")
    val r = outBytes(a).toDouble / outBytes(b).toDouble
    SimLog.check(scala.math.abs(r - ratio) / ratio < tol,
      f"[ratio] port$a/port$b 字节比 $r%.4f 偏离设定 $ratio%.4f 超容差 $tol%.4f (bytes=${outBytes(a)}/${outBytes(b)})")
  }

  /** 双端口严格交替检查（等权等长饱和、Stream 无 pipe） */
  def checkAlternation(): Unit = {
    SimLog.check(portNumber == 2, "[alt] 仅支持双端口")
    for (k <- 1 until outPortSeq.size) {
      SimLog.check(outPortSeq(k) != outPortSeq(k - 1),
        s"[alt] 第 $k 个输出与前一拍同端口 ${outPortSeq(k)}（未严格交替）")
    }
  }
}

/**
 * Stream[Fragment] 场景仿真环境（原始报文分片传输，length 尾拍有效）
 *
 * 与 Stream 环境共用账本模型/记分板口径；差异：
 *  - 驱动多拍包，包内 valid 不撤回（输入契约），非尾拍 length 填 0（垃圾）验证尾拍采样
 *  - 结算事件 fire = lastFire；输出监视额外检查整包锁定（包内 portId/seq 不交织）
 */
class StreamFragmentByteWrrSimEnv(config: ByteWrrConfig, seqWidth: Int = 16)
    extends StreamFragmentByteWrr[WrrPayload](config, new WrrPayload(config, seqWidth), (p: WrrPayload) => p.length) with WrrSimBoot {

  /*** test 侧暴露账本寄存器与组合信号 ***/
  core.credit.foreach(_.simPublic())
  core.has_credit.foreach(_.simPublic())
  core.round_loaded.foreach(_.simPublic())
  core.need_refill.simPublic()
  core.eligible.foreach(_.simPublic())

  import config._

  val portNum = portNumber // 供测试访问通道数

  val inQueue   = Array.fill(portNumber)(mutable.Queue[(Int, Int, Int)]()) // (seq, length, beats)
  val nextSeq   = Array.fill(portNumber)(0)
  val inCnt     = Array.fill(portNumber)(0L)
  val outCnt    = Array.fill(portNumber)(0L)
  val inBytes   = Array.fill(portNumber)(0L)
  val outBytes  = Array.fill(portNumber)(0L)
  val cfgVal    = Array.fill(portNumber)(maxPacketBytes)
  val outPortSeq = ArrayBuffer[Int]()
  var outFireCount = 0L
  var driveFactor = 1.0f
  var readyFactor = 1.0f

  def init(): Unit = {
    for (i <- 0 until portNumber) {
      io.port_in(i).valid #= false
      io.port_in(i).last #= false
      io.port_in(i).fragment.portId #= 0
      io.port_in(i).fragment.seq #= 0
      io.port_in(i).fragment.length #= 0
      io.credit_cfg(i) #= cfgVal(i)
    }
    io.port_out.ready #= true
    SimLog.log(s"[init] portNumber=$portNumber qMax=$qMax maxPacket=$maxPacketBytes creditWidth=$creditWidth")
  }

  /** 入队一个待发包（beats=分片拍数） */
  def pushPacket(i: Int, seq: Int, length: Int, beats: Int): Unit = {
    require(length >= 1 && length <= maxPacketBytes, s"length $length out of [1,$maxPacketBytes]")
    require(beats >= 1, s"beats $beats must >= 1")
    inQueue(i).enqueue((seq, length, beats))
  }

  def setCfg(i: Int, v: Int): Unit = {
    require(v >= maxPacketBytes && v <= qMax, s"cfg $v out of [$maxPacketBytes,$qMax]")
    cfgVal(i) = v
    io.credit_cfg(i) #= v
    SimLog.log(s"[cfg] port $i := $v")
  }

  def waitCycles(n: Int): Unit = clockDomain.waitSampling(n)

  def start(): Unit = {
    forkInputDrivers()
    forkReadyDriver()
    forkOutputMonitor()
    forkLedgerChecker()
    new SimStreamAssert(io.port_out, clockDomain)
  }

  /** 每端口输入驱动：多拍包，包内 valid 保持；非尾拍 length=0（垃圾），尾拍 length 有效 */
  private def forkInputDrivers(): Unit = {
    for (i <- 0 until portNumber) {
      fork {
        while (true) {
          if (inQueue(i).nonEmpty && simRandom.nextFloat() < driveFactor) {
            val (s, l, beats) = inQueue(i).dequeue()
            for (b <- 0 until beats) {
              io.port_in(i).fragment.portId #= i
              io.port_in(i).fragment.seq #= s
              io.port_in(i).fragment.length #= (if (b == beats - 1) l else 0)
              io.port_in(i).last #= (b == beats - 1)
              io.port_in(i).valid #= true
              clockDomain.waitSamplingWhere(io.port_in(i).ready.toBoolean) // 包内保持 valid 直到本拍握手
            }
            inCnt(i) += 1
            inBytes(i) += l
            SimLog.log(s"[in] port $i seq $s len $l beats $beats")
          } else {
            io.port_in(i).valid #= false
            io.port_in(i).last #= false
            clockDomain.waitSampling()
          }
        }
      }
    }
  }

  private def forkReadyDriver(): Unit = fork {
    while (true) {
      io.port_out.ready #= (simRandom.nextFloat() < readyFactor)
      clockDomain.waitSampling()
    }
  }

  /** 输出监视：整包锁定（包内 portId/seq 恒定）+ 尾拍 per-port 保序/完整性 + 字节计数 */
  private def forkOutputMonitor(): Unit = fork {
    var inPacket = false
    var curPid = -1
    var curSeq = -1
    while (true) {
      clockDomain.waitSampling()
      if (io.port_out.valid.toBoolean && io.port_out.ready.toBoolean) {
        val pid  = io.port_out.fragment.portId.toInt
        val s    = io.port_out.fragment.seq.toInt
        val l    = io.port_out.fragment.length.toInt
        val last = io.port_out.last.toBoolean
        if (!inPacket) {
          inPacket = true; curPid = pid; curSeq = s
        } else {
          SimLog.check(pid == curPid && s == curSeq,
            s"[frag] 整包交织：包内出现 port $pid seq $s，期望 port $curPid seq $curSeq")
        }
        if (last) {
          SimLog.check(pid == curPid && s == curSeq, "[frag] 尾拍来源与首拍不一致")
          SimLog.check(s == nextSeq(pid), s"[out] port $pid 保序失败：期望 seq ${nextSeq(pid)} 实得 $s（重复/乱序）")
          nextSeq(pid) += 1
          outCnt(pid) += 1
          outBytes(pid) += l
          outPortSeq += pid
          outFireCount += 1
          SimLog.log(s"[out] port $pid seq $s len $l last")
          inPacket = false
        }
      }
    }
  }

  /** 白盒逐拍账本比对：fire=lastFire，length 尾拍采样 */
  private def forkLedgerChecker(): Unit = fork {
    val model = new WrrLedgerModel(config)
    var cyc = 0
    while (true) {
      clockDomain.waitSampling()
      cyc += 1
      val valid = Array.tabulate(portNumber)(i => io.port_in(i).valid.toBoolean)
      val fire  = Array.tabulate(portNumber)(i =>
        io.port_in(i).valid.toBoolean && io.port_in(i).ready.toBoolean && io.port_in(i).last.toBoolean)
      val len   = Array.tabulate(portNumber)(i => io.port_in(i).fragment.length.toInt)
      val cfgS  = Array.tabulate(portNumber)(i => io.credit_cfg(i).toInt)
      for (i <- 0 until portNumber) {
        SimLog.check(model.credit(i) == core.credit(i).toBigInt.toInt,
          s"[ledger] credit[$i] 模型=${model.credit(i)} DUT=${core.credit(i).toBigInt.toInt}")
        SimLog.check(model.loaded(i) == core.round_loaded(i).toBoolean,
          s"[ledger] round_loaded[$i] 模型=${model.loaded(i)} DUT=${core.round_loaded(i).toBoolean}")
        SimLog.check(model.hasCredit(i) == core.has_credit(i).toBoolean,
          s"[ledger] has_credit[$i] 模型=${model.hasCredit(i)} DUT=${core.has_credit(i).toBoolean}")
      }
      model.combinational(valid)
      SimLog.check(model.needRefill == core.need_refill.toBoolean,
        s"[ledger] need_refill 模型=${model.needRefill} DUT=${core.need_refill.toBoolean}")
      for (i <- 0 until portNumber) {
        SimLog.check(model.eligible(i) == core.eligible(i).toBoolean,
          s"[ledger] eligible[$i] 模型=${model.eligible(i)} DUT=${core.eligible(i).toBoolean}")
      }
      // 注：need_refill 非普遍单拍脉冲（单端口饱和 Q=len 可持续为 1，功能正确），其值已由上方逐拍比对覆盖
      model.advance(valid, fire, len, cfgS)
      if (cyc % 2000 == 0) SimLog.log(s"[ledger] cyc=$cyc refill=${model.needRefill} credit=[${model.credit.mkString(",")}] loaded=[${model.loaded.mkString(",")}] hasCr=[${model.hasCredit.mkString(",")}] elig=[${model.eligible.mkString(",")}]")
    }
  }

  /** T1 复位初值检查 */
  def checkResetState(): Unit = {
    for (i <- 0 until portNumber) {
      SimLog.check(core.credit(i).toBigInt.toInt == 0, s"credit[$i] 复位非 0")
      SimLog.check(!core.has_credit(i).toBoolean, s"has_credit[$i] 复位非 False")
      SimLog.check(!core.round_loaded(i).toBoolean, s"round_loaded[$i] 复位非 False")
      SimLog.check(core.eligible(i).toBoolean, s"eligible[$i] 复位应为 True（~loaded）")
    }
    SimLog.check(!core.need_refill.toBoolean, "无 valid 时 need_refill 应为 0")
  }

  /** T2 单端口独占检查 */
  def checkOnlyPortActive(active: Int): Unit = {
    for (i <- 0 until portNumber) if (i != active) SimLog.check(outBytes(i) == 0, s"空闲 port $i 不应有输出")
    SimLog.check(outBytes(active) > 0, s"port $active 应有输出")
  }

  def checkAllConsumed(): Unit = {
    // 排空 pipe 与在途包：停止呈现新包、下游全收，等待若干拍后比对输入/输出计数（避免同沿竞争与在途误报）
    driveFactor = 0.0f; readyFactor = 1.0f
    clockDomain.waitSampling(200)
    for (i <- 0 until portNumber) {
      SimLog.check(outCnt(i) == inCnt(i), s"[score] port $i 丢失：输入 fire ${inCnt(i)} 输出 ${outCnt(i)}")
    }
  }

  /** 汇总日志：各端口输入/输出字节、份额、剩余未消费包数（供定位公平性/完整性问题） */
  def logSummary(): Unit = {
    val total = outBytes.sum.toDouble
    SimLog.log(s"[summary] outFireCount=$outFireCount totalOutBytes=${outBytes.sum}")
    for (i <- 0 until portNumber) {
      val share = if (total > 0) outBytes(i) / total else 0.0
      SimLog.log(f"[summary] port $i: inBytes=${inBytes(i)} outBytes=${outBytes(i)} share=$share%.4f cfg=${cfgVal(i)} inCnt=${inCnt(i)} outCnt=${outCnt(i)}")
    }
  }

  def checkFairness(tol: Double): Unit = {
    val total = outBytes.sum.toDouble
    SimLog.check(total > 0, "[fair] 无输出字节")
    val sumCfg = cfgVal.map(_.toDouble).sum
    for (i <- 0 until portNumber) {
      val share = outBytes(i) / total
      val exp   = cfgVal(i) / sumCfg
      SimLog.check(scala.math.abs(share - exp) < tol,
        f"[fair] port $i 字节份额 $share%.4f 偏离期望 $exp%.4f 超容差 $tol%.4f (outBytes=${outBytes(i)})")
    }
  }

  /** 两端口输出字节配比检查：outBytes(a)/outBytes(b) ≈ ratio（须满压力稳态窗口内测量） */
  def checkByteRatio(a: Int, b: Int, ratio: Double, tol: Double): Unit = {
    SimLog.check(outBytes(b) > 0, s"[ratio] port $b 无输出字节")
    val r = outBytes(a).toDouble / outBytes(b).toDouble
    SimLog.check(scala.math.abs(r - ratio) / ratio < tol,
      f"[ratio] port$a/port$b 字节比 $r%.4f 偏离设定 $ratio%.4f 超容差 $tol%.4f (bytes=${outBytes(a)}/${outBytes(b)})")
  }
}