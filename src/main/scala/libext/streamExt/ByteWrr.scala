package libext.streamExt

import spinal.core._
import spinal.lib._

/**
 * 面向字节的带权重 RR 调度配置
 *
 * 软件按 doc/byte_wrr.md 四步换算得到每路配额 Q（credit_cfg），本核只保存相对字节配额：
 *   g = gcd(R[i]); w[i] = R[i]/g; k = ceil(MAX_PACKET_BYTES/min(w[i])); Q[i] = k*w[i]
 *
 * @param portNumber     输入通道数（>=2，单通道无仲裁意义且 Factory 的 chosen 位宽为 0）
 * @param qMax           软件可能下发的最大配额 Q，要求 qMax >= maxPacketBytes
 * @param maxPacketBytes 最大整包长度 MAX_PACKET_BYTES，被接受报文须满足 1<=length<=MAX_PACKET_BYTES
 * @param m2sPipe        是否在每路 S2M 之后（下游侧）插入一级 M2S（寄存 valid/payload，纯寄存器输出面向仲裁器）
 * @param s2mPipe        是否在每路 continueWhen 之后（上游侧）插入一级 S2M（skid 缓冲，寄存 ready，纯寄存器输出面向上游）
 */
case class ByteWrrConfig(portNumber: Int, qMax: Int, maxPacketBytes: Int,
                         m2sPipe: Boolean = false, s2mPipe: Boolean = false) {
  require(portNumber >= 2, s"portNumber $portNumber is less than 2")
  require(maxPacketBytes >= 1, s"maxPacketBytes $maxPacketBytes is less than 1")
  require(qMax >= maxPacketBytes, s"qMax $qMax must be >= maxPacketBytes $maxPacketBytes (Q>=MAX_PACKET_BYTES)")

  val cfgWidth: Int = log2Up(qMax + 1)
  val lengthWidth: Int = log2Up(maxPacketBytes + 1)
  val creditWidth: Int = cfgWidth + 1 // SInt，覆盖 [-MAX_PACKET_BYTES, qMax]
}

/**
 * 调度核账本（协议无关 Area）
 *
 * 实现 doc/byte_wrr.md 的 credit/has_credit/round_loaded/need_refill 状态机与资格判定，
 * 两场景（Stream / Stream[Fragment]）共用，杜绝口径分叉。仲裁本身不在本核内：
 * 输出 eligible 由包装层经 continueWhen 门控后接 StreamArbiterFactory。
 *
 * 关键口径（均经源码核实与逐拍推演，见文档「实现结构（定稿）」）：
 *  - need_refill 用原始 valid 计算（不能用门控后 valid，否则组合环），至多单拍脉冲
 *  - 全部寄存器读拍初状态、同沿写回；round_loaded 清零与仲裁共用同一份拍初 need_refill
 *  - settle_fire 由包装层派生：Stream=fire，Fragment=lastFire（round_loaded 置位与结算同事件）
 *  - 资格不变式：已提出端口 fire 前不会失格（refill 沿清 loaded，次拍 ~loaded 接管）
 *
 * @param portValid    每路原始 valid（未经门控）
 * @param settleFire   每路结算事件（每拍至多一路有效）
 * @param packetLength 每路包长，结算拍有效（Fragment 场景尾拍采样）
 * @param creditCfg    每路配额 Q，结算拍采样当时有效值
 */
private class ByteWrrCore(config: ByteWrrConfig)(
    portValid: Vec[Bool],
    settleFire: Vec[Bool],
    packetLength: Vec[UInt],
    creditCfg: Vec[UInt]
) extends Area {
  import config._

  /*** 账本寄存器 ***/
  // credit 初值 0，has_credit 伴生初值 False（0 非正余额），round_loaded 初值 False
  val credit = Vec(RegInit(S(0, creditWidth bits)), portNumber)
  val has_credit = Vec(RegInit(False), portNumber)
  val round_loaded = Vec(RegInit(False), portNumber)

  /*** need_refill：所有 valid 通道均已领取且余额非正（≤0）时开启下一轮（组合脉冲） ***/
  // 必须用原始 portValid，门控后 valid 会形成 need_refill→eligible→gated_valid→need_refill 组合环
  val active_term = Vec((0 until portNumber).map(i => portValid(i) && (has_credit(i) || !round_loaded(i))))
  val need_refill = portValid.orR && !active_term.orR

  /*** 每路资格（不含 valid，continueWhen 内部与 valid 相与） ***/
  val eligible = Vec((0 until portNumber).map(i => need_refill || !round_loaded(i) || has_credit(i)))

  /*** 账本更新：同拍初态、同沿写回 ***/
  val credit_next = Vec(SInt(creditWidth bits), portNumber)
  for (i <- 0 until portNumber) {
    // 领取条件：本轮首次（need_refill 或拍初未领取）则加 Q，否则仅扣 length
    val take_quota = need_refill || !round_loaded(i)
    // UInt→SInt 必须先 resize 零扩展再 asSInt，避免 qMax=2^m-1 时 MSB=1 误判为负
    val q = creditCfg(i).resize(creditWidth).asSInt
    val len = packetLength(i).resize(creditWidth).asSInt

    credit_next(i) := credit(i)
    when(settleFire(i)) {
      // 范围不变式：loaded=0 ⟹ credit<=0，故 credit+Q-len ∈ [-MAX, qMax]，
      // 加法在扩展位宽上计算后 resize 截回 creditWidth 不丢信息
      credit_next(i) := (credit(i) + (take_quota ? q | S(0, creditWidth bits)) - len).resize(creditWidth)
    } elsewhen(!portValid(i)) {
      // 非结算拍对真空闲通道钳位 min(credit,0)：轮内 use-it-or-lose-it，防囤积突发
      credit_next(i) := credit(i).msb ? credit(i) | S(0, creditWidth bits)
    }

    credit(i) := credit_next(i)
    // 伴生寄存器：正余额（credit>0）即有令牌 = 符号位为 0 且非零，位运算实现避免比较器
    // 与 credit 同沿写回，仲裁路径只读寄存器输出
    has_credit(i) := !credit_next(i).msb && credit_next(i).asBits.orR

    // 显式优先级（与文档流程图一致）：结算 fire 置位优先，其次 refill 清零，否则保持
    when(settleFire(i)) {
      round_loaded(i) := True
    } elsewhen(need_refill) {
      round_loaded(i) := False
    }
  }
}

/**
 * Stream 场景包装：每个报文占一拍，info 含 length
 *
 * 结算事件 = fire（单拍即整包），RR 逐 fire 推进（transactionLock）。
 * 来源锁定由 Factory 在提出时建立（locked setWhen(output.valid)），反压期间不切换来源。
 *
 * @param payloadType 载荷类型（须含 length 字段，由 lengthOf 提取）
 * @param lengthOf    从载荷提取包长（字节计），握手拍有效
 */
class StreamByteWrr[T <: Data](config: ByteWrrConfig, payloadType: HardType[T], lengthOf: T => UInt) extends Component {
  val io = new Bundle {
    val port_in = Vec(slave Stream (payloadType), config.portNumber)
    val port_out = master Stream (payloadType)
    val credit_cfg = Vec(in UInt (config.cfgWidth bits), config.portNumber)
  }
  noIoPrefix()

  /*** 结算事件与包长采样（单拍包：fire 即结算） ***/
  val settle_fire = Vec(io.port_in.map(_.fire))
  val packet_length = Vec(io.port_in.map(p => lengthOf(p.payload)))

  /*** 账本与资格 ***/
  private[streamExt] val core = new ByteWrrCore(config)(Vec(io.port_in.map(_.valid)), settle_fire, packet_length, io.credit_cfg)

  /*** 资格门控 + 参数化时序 pipe + 库仲裁器（不自管掩码） ***/
  // 顺序 S2M 在前、M2S 在后（库标准 StreamPipe.FULL / <-/<，Stream.scala:25-27/155-159）：
  // s2m 寄存 ready 纯寄存器输出面向上游，m2s 寄存 valid/payload 纯寄存器输出面向仲裁器，
  // 组合逻辑（skid mux/collapsBubble OR）全部埋入链内终止于寄存器 D 端；反序会在接口暴露 OR/Mux
  // 结算点仍在 port_in 握手（被本核接受，含 pipe 吸收），pipe 有序不改变每端口结算顺序
  val gated = io.port_in.zip(core.eligible).map { case (p, e) =>
    val s0 = p.continueWhen(e)
    val s1 = if (config.s2mPipe) s0.s2mPipe() else s0
    if (config.m2sPipe) s1.m2sPipe() else s1
  }
  io.port_out << StreamArbiterFactory().roundRobin.transactionLock.on(gated)
}

/**
 * Stream[Fragment] 场景包装：原始报文分片传输，length 尾拍有效
 *
 * 结算事件 = lastFire（尾拍结算），RR 逐整包推进（fragmentLock 锁定到 fire && last）。
 * round_loaded 置位与结算同事件（lastFire），不得首拍 fire 置 1——否则 refill 获资格
 * 端口在包中途出现 loaded=1 且 credit 未扣的失格窗口，fragmentLock 下死锁。
 *
 * 输入契约：包内 fragment 连续（valid 不中途撤回），length 仅尾拍有效。
 *
 * @param payloadType 分片载荷类型（须含 length 字段，由 lengthOf 提取）
 * @param lengthOf    从分片载荷提取包长（字节计），尾拍采样
 */
class StreamFragmentByteWrr[T <: Data](config: ByteWrrConfig, payloadType: HardType[T], lengthOf: T => UInt) extends Component {
  val io = new Bundle {
    val port_in = Vec(slave Stream (Fragment(payloadType)), config.portNumber)
    val port_out = master Stream (Fragment(payloadType))
    val credit_cfg = Vec(in UInt (config.cfgWidth bits), config.portNumber)
  }
  noIoPrefix()

  /*** 结算事件与包长采样（尾拍结算：lastFire 采样 length） ***/
  val settle_fire = Vec(io.port_in.map(_.lastFire))
  val packet_length = Vec(io.port_in.map(p => lengthOf(p.fragment)))

  /*** 账本与资格（与 Stream 场景共用同一份状态机） ***/
  private[streamExt] val core = new ByteWrrCore(config)(Vec(io.port_in.map(_.valid)), settle_fire, packet_length, io.credit_cfg)

  /*** 资格门控 + 参数化时序 pipe + 库仲裁器（fragmentLock 逐整包推进） ***/
  // 顺序 S2M 在前、M2S 在后（库标准 StreamPipe.FULL / <-/<）：两侧接口均为纯寄存器输出
  // 结算点仍在 port_in 尾拍握手（lastFire），pipe 有序不改变每端口结算顺序
  val gated = io.port_in.zip(core.eligible).map { case (p, e) =>
    val s0 = p.continueWhen(e)
    val s1 = if (config.s2mPipe) s0.s2mPipe() else s0
    if (config.m2sPipe) s1.m2sPipe() else s1
  }
  io.port_out << StreamArbiterFactory().roundRobin.fragmentLock.on(gated)
}

/*** 生成入口 ***/
object StreamByteWrrApp extends App {
  // 演示：4 通道，qMax=4096B，最大包 256B，载荷以 9bit UInt 直接表示 length
  SpinalSystemVerilog(new StreamByteWrr(ByteWrrConfig(4, 4096, 256), UInt(9 bits), (p: UInt) => p))
}

object StreamFragmentByteWrrApp extends App {
  SpinalSystemVerilog(new StreamFragmentByteWrr(ByteWrrConfig(4, 4096, 256), UInt(9 bits), (p: UInt) => p))
}

/*** 时序优化变体生成入口（M2S=1 + S2M=1，独立模块名避免覆盖默认变体 RTL） ***/
object StreamByteWrrPipedApp extends App {
  SpinalSystemVerilog(new StreamByteWrr(ByteWrrConfig(4, 4096, 256, m2sPipe = true, s2mPipe = true), UInt(9 bits), (p: UInt) => p).setDefinitionName("StreamByteWrrPiped"))
}

object StreamFragmentByteWrrPipedApp extends App {
  SpinalSystemVerilog(new StreamFragmentByteWrr(ByteWrrConfig(4, 4096, 256, m2sPipe = true, s2mPipe = true), UInt(9 bits), (p: UInt) => p).setDefinitionName("StreamFragmentByteWrrPiped"))
}