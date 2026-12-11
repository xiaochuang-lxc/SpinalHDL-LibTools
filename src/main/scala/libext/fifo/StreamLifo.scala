package libext.fifo

import spinal.core._
import spinal.lib._

/** StreamLifo 配置：RAM 背书命令/响应式 LIFO。
 *  契约见 doc/design/StreamLifo.md：readLatency≥2（block RAM 区间）、depth 2 幂≥2（sp 免回绕比较）。 */
case class StreamLifoConfig[T <: Data](
    dataType: HardType[T],
    depth: Int,
    readLatency: Int
) {
  require(readLatency >= 2, "readLatency must be >= 2 (block RAM region)")
  require(depth >= 2 && isPow2(depth), "depth must be power of 2") // isPow2: core Misc.scala:72，bitCount==1，0/负数均 false
  val addrW: Int = log2Up(depth)
}

/** RAM LIFO（read-on-pop 命令/响应式，方案 A）。
 *  popCmd fire 即 pop 线性化点：当拍发读、sp--；popRsp 在 N 拍后交付 cmd 拍采样的栈顶旧值。
 *  严格 LIFO 由"readSync 采样定格 + readFirst 同拍采旧"保证，零旁路逻辑（设计文档 §4.3 S1–S4）。 */
class StreamLifo[T <: Data](val config: StreamLifoConfig[T]) extends Component {
  import config._

  val io = new Bundle {
    val push      = slave Stream (dataType())        // 压入元素，仅受满反压
    val popCmd    = slave(Event)                   // 弹出命令（Event=Stream[NoData]，无 payload 仅握手），空栈反压
    val popRsp    = master Flow (dataType())         // 弹出数据，无反压，cmd fire 后第 N 拍 valid
    val occupancy = out UInt (addrW + 1 bits)        // 逻辑占用数 = sp，cmd fire 即减（不含在途 rsp）
  }
  noIoPrefix()

  /*** 栈指针计数：stack_pointer = 占用数 = 下一压入地址（0..depth），push fire ++ / cmd fire -- / 同拍净 0。
   *   次态显式聚合为 stack_pointer_next，供指针寄存与 full/empty 标志寄存复用（免重复 mux） ***/
  val stack_pointer      = RegInit(U(0, addrW + 1 bits))
  val stack_pointer_next = UInt(addrW + 1 bits)
  when(io.push.fire && io.popCmd.fire) {
    stack_pointer_next := stack_pointer // 同拍收发：复用被弹槽，占用不变
  } elsewhen (io.push.fire) {
    stack_pointer_next := stack_pointer + 1
  } elsewhen (io.popCmd.fire) {
    stack_pointer_next := stack_pointer - 1
  } otherwise {
    stack_pointer_next := stack_pointer
  }
  stack_pointer := stack_pointer_next

  /*** 满/空判定：depth 为 2 幂且指针范围 [0, depth]，满 ⟺ 最高位为 1（唯一值 depth），空 ⟺ 全 0。
   *   msb/orR 位运算替代全宽比较器（工程约定：符号/零/边界检测用位运算）。
   *   取反放寄存器 D 端：端口由寄存器 Q 端直驱，寄存器后零组合逻辑 ***/
  val push_ready_flag = RegNext(!stack_pointer_next.msb, True)
  val cmd_ready_flag  = RegNext(stack_pointer_next.orR, False)

  /*** 握手 ready：纯寄存器输出，由次态派生（与指针同沿更新，当拍语义不变，push_ready_flag(t)==!stack_pointer(t).msb）。
   *   禁止对现态译码直接 RegNext——滞后一拍会满当拍溢出/空当拍虚假 cmd（C5） ***/
  io.push.ready   := push_ready_flag
  io.popCmd.ready := cmd_ready_flag
  io.occupancy    := stack_pointer

  /*** RAM：1 写端口 + 1 readSync(readFirst) 读端口（readFirst 发射前提 C2：单写口/无 readWriteSync/同域） ***/
  val mem = Mem(dataType, depth)

  // 写地址 mux：同拍收发时 push 复用被弹槽 stack_pointer-1，否则写 stack_pointer（C1，数据路径 mux，输出进 mem 写端口）
  val waddr = (io.popCmd.fire ? (stack_pointer - 1) | stack_pointer).resize(addrW)
  mem.write(address = waddr, data = io.push.payload, enable = io.push.fire)

  // 读地址 stack_pointer-1：显式 resize（Mem 端口位宽硬检查 Mem.scala:870/763）；
  // stack_pointer=0 时减 1 回绕为 depth-1，但 enable=cmd.fire=0 门控，无读发生、无害
  val raddr = (stack_pointer - 1).resize(addrW)
  // readUnderWrite=readFirst：同拍同地址碰撞返回旧值（pop 拿旧栈顶，push 写新元素）；
  // 发射器将读置于与写同 always 块且写之前（ComponentEmitterVerilog.scala:1414–1423，1.11.0 已核实）
  val mem_rdata = mem.readSync(address = raddr, enable = io.popCmd.fire, readUnderWrite = readFirst)

  /*** 响应链：valid 走 Delay(cmd.fire, N)，数据走 readSync 固有 1 拍 + Delay(N-1)，两者同于 t0+N 对齐。
   *   数据链无条件移位：!valid 期间 payload 为旧值/X 属预期，DV 仅在 valid 拍采样（文档 §8） ***/
  val rsp_valid = Delay(io.popCmd.fire, readLatency, init = False)
  val rsp_data  = Delay(mem_rdata, readLatency - 1)
  io.popRsp.valid   := rsp_valid
  io.popRsp.payload := rsp_data
}

object StreamLifo {
  def apply[T <: Data](dataType: HardType[T], depth: Int, readLatency: Int): StreamLifo[T] =
    new StreamLifo(StreamLifoConfig(dataType, depth, readLatency))
}

/** 代表配置生成检查（任务 2.3）：N=2/3 × depth=16/1024，SpinalConfig 三件套；
 *  另以 readLatency=1 验证 require 在 elaboration 期拒绝。 */
object StreamLifoApp extends App {
  val cfg = SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false)
  for (n <- Seq(2, 3); d <- Seq(16, 1024)) {
    cfg.copy(targetDirectory = s"simWorkspace/StreamLifo_gen/n${n}_d$d")
      .generateSystemVerilog(StreamLifo(UInt(8 bits), d, n))
  }
  try {
    cfg.generateSystemVerilog(StreamLifo(UInt(8 bits), 16, 1))
    println("[StreamLifoApp] ERROR: readLatency=1 was not rejected")
  } catch {
    case e: IllegalArgumentException =>
      println(s"[StreamLifoApp] readLatency=1 rejected as expected: ${e.getMessage}")
  }
}