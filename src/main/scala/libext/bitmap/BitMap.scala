package libext.bitmap

import spinal.core._
import spinal.lib._
import libext.memext.MemWriteFirst

/** BitMap 配置：完成指针乱序接收、严格按序输出、RAM+ping-pang 缓冲、release 清零信用流控。
 *  bitmapNum 须为 ramDataWidth 整数倍且至少 2 个 entry（ping-pang）。 */
case class BitMapConfig(
    bitmapNum: Int,
    ramDataWidth: Int,
    dualRamEn: Boolean = false,
    dumpEn: Boolean = false
) {
  require(isPow2(ramDataWidth), "ramDataWidth 须为 2 的幂")
  require(bitmapNum % ramDataWidth == 0, "bitmapNum 须为 ramDataWidth 整数倍")
  require(bitmapNum >= 2 * ramDataWidth, "ping-pang 需至少 2 个 entry")
  val depth: Int     = bitmapNum / ramDataWidth
  val depthPow2: Boolean = isPow2(depth)
  val ptrW: Int      = log2Up(bitmapNum)
  val addrW: Int     = log2Up(depth)
  val idxW: Int      = log2Up(ramDataWidth)
}

class BitMap(val config: BitMapConfig) extends Component {
  import config._

  val io = new Bundle {
    val cmpl      = slave Flow (UInt(ptrW bits))                       // 乱序完成指针输入（无反压）
    val avail     = master Stream (UInt(ptrW bits))                    // 严格按序输出已完成指针
    val release   = master Flow (UInt(log2Up(ramDataWidth + 1) bits))  // 清零信用：恒为 ramDataWidth
    val dump      = dumpEn generate (slave Stream (UInt(ptrW bits)))   // 状态查询输入
    val dumpRsp   = dumpEn generate (master Flow (Bool()))             // 查询结果（与查询同序）
    val init_done = out Bool()                                         // 上电初始化完成
  }
  noIoPrefix()

  /*** 地址递增回绕：depth 为 2 幂时自然溢出回绕（免 ==depth-1 比较）；否则显式回绕 ***/
  def wrapInc(addr: UInt): UInt = {
    if (depthPow2) (addr + U(1, addrW bits))
    else ((addr === U(depth - 1, addrW bits)) ? U(0, addrW bits) | (addr + U(1, addrW bits)))
  }

  /*** RAM 例化：单份用 ram0；双份 ram0=fetch 读、ram1=cmpl/clear/init/dump 读，两份镜像写 ***/
  val ram0 = MemWriteFirst(Bits(ramDataWidth bits), depth, 3)
  val ram1 = dualRamEn generate MemWriteFirst(Bits(ramDataWidth bits), depth, 3)

  /*** ping-pang 状态 ***/
  val sel_primary    = RegInit(True)
  val primary_bitmap = Reg(Bits(ramDataWidth bits)) init (0)
  val backup_bitmap  = Reg(Bits(ramDataWidth bits)) init (0)
  val bit_index      = UInt(idxW bits) setAsReg () init (0)
  val primary_addr   = UInt(addrW bits) setAsReg () init (0)
  val backup_addr    = UInt(addrW bits) setAsReg () init (1)

  /*** 头阻塞按序扫描：bit_index 指向下一待输出指针，仅 fire 才前进（D1） ***/
  val avail_tmp = Stream(UInt(ptrW bits))
  avail_tmp.payload := sel_primary ? (primary_addr @@ bit_index) | (backup_addr @@ bit_index)

  /*** 轮换与次态地址 ***/
  val rotate_primary    = avail_tmp.fire && bit_index.andR && sel_primary
  val rotate_backup     = avail_tmp.fire && bit_index.andR && (!sel_primary)
  val primary_addr_next = rotate_primary ? wrapInc(backup_addr) | primary_addr
  val backup_addr_next  = rotate_backup ? wrapInc(primary_addr) | backup_addr
  when(rotate_primary || rotate_backup) { sel_primary := !sel_primary }
  when(rotate_primary) { primary_addr := primary_addr_next }
  when(rotate_backup) { backup_addr := backup_addr_next }

  /*** cmpl 译码与命中判定（D2：只比当前 entry 地址寄存器，短组合路径；轮换拍 incoming cmpl 判 miss 走 RAM，经 fetch+2 bypass 回 buffer） ***/
  val cmpl_addr        = io.cmpl.payload(ptrW - 1 downto idxW)
  val cmpl_index       = io.cmpl.payload(0, idxW bits)
  val cmpl_index_oh    = UIntToOh(cmpl_index)
  val cmpl_hit_primary = cmpl_addr === primary_addr
  val cmpl_hit_backup  = cmpl_addr === backup_addr
  val cmpl_event       = Stream(UInt(addrW bits))
  cmpl_event.valid   := io.cmpl.valid && (!cmpl_hit_primary) && (!cmpl_hit_backup)
  cmpl_event.payload := cmpl_addr

  /*** fetch 读请求（轮换拍锁存地址：valid/payload 保持到 fire；锁存值兼作装载守卫目标，防 W=2/3 fetch 装载与轮换重叠） ***/
  val primary_read_event, backup_read_event = Stream(UInt(addrW bits))
  val primary_read_valid = RegInit(False)
  val primary_fetch_addr = Reg(UInt(addrW bits)) init (0)
  when(rotate_primary) { primary_read_valid := True; primary_fetch_addr := primary_addr_next } elsewhen (primary_read_event.fire) { primary_read_valid := False }
  primary_read_event.valid   := primary_read_valid
  primary_read_event.payload := primary_fetch_addr
  val backup_read_valid = RegInit(False)
  val backup_fetch_addr = Reg(UInt(addrW bits)) init (1)
  when(rotate_backup) { backup_read_valid := True; backup_fetch_addr := backup_addr_next } elsewhen (backup_read_event.fire) { backup_read_valid := False }
  backup_read_event.valid   := backup_read_valid
  backup_read_event.payload := backup_fetch_addr

  /*** fetch fire 共享移位链（d1/d2/d3 复用，省重复 Delay）；d3 即读回完成标记 ***/
  val primary_fire_d1 = RegNext(primary_read_event.fire, False)
  val primary_fire_d2 = RegNext(primary_fire_d1, False)
  val primary_fire_d3 = RegNext(primary_fire_d2, False)
  val backup_fire_d1  = RegNext(backup_read_event.fire, False)
  val backup_fire_d2  = RegNext(backup_fire_d1, False)
  val backup_fire_d3  = RegNext(backup_fire_d2, False)
  val primary_read_finished = primary_fire_d3
  val backup_read_finished  = backup_fire_d3
  // fetch 在途（请求未 fire + fire 后读回未装载 fire..fire+3），供 dump 判定是否走 RAM 读
  val primary_inflight = primary_read_valid || primary_read_event.fire || primary_fire_d1 || primary_fire_d2 || primary_fire_d3
  val backup_inflight  = backup_read_valid || backup_read_event.fire || backup_fire_d1 || backup_fire_d2 || backup_fire_d3

  /*** 共享扫描指针：init 与 clr 互斥相位复用同一计数器（init 先扫全表，clr 后按消耗清理） ***/
  val scan_ptr = UInt(addrW bits) setAsReg () init (0)

  /*** 双 RAM 清理引擎（D5/D6：信用计数，先读后写 0） ***/
  val clr_pending = Reg(UInt(log2Up(depth + 1) bits)) init (0)
  val clr_read    = Stream(UInt(addrW bits))
  val clr_rd_done = Delay(clr_read.fire, 3, init = False)
  val clr_full    = clr_pending === (depth - 1)
  if (dualRamEn) {
    clr_read.valid   := clr_pending =/= 0
    clr_read.payload := scan_ptr
    val clr_inc = rotate_primary || rotate_backup
    when(clr_inc && !clr_read.fire) { clr_pending := clr_pending + 1 } elsewhen (!clr_inc && clr_read.fire) { clr_pending := clr_pending - 1 }
  } else {
    clr_read.valid   := False
    clr_read.ready   := False
    clr_read.payload := 0
  }

  /*** 上电初始化（D10：先读后写 0 全表；单 RAM 并入 ram0 仲裁，双 RAM 走 ram1） ***/
  val init_running = RegInit(True)
  val init_read    = Stream(UInt(addrW bits))
  init_read.valid   := init_running
  init_read.payload := scan_ptr
  val init_rd_done  = Delay(init_read.fire, 3, init = False)
  val init_last_fire = init_read.fire && (scan_ptr === U(depth - 1, addrW bits))
  when(init_last_fire) { init_running := False }
  // 扫描指针推进：init fire 与 clr fire 互斥，共用 wrapInc
  when(init_read.fire || clr_read.fire) { scan_ptr := wrapInc(scan_ptr) }
  // init_done 在最后一次写 0 完成后置位（Delay 返回单独命名）
  val init_last_wr  = Delay(init_last_fire, 3, init = False)
  val init_done_reg = RegInit(False)
  when(init_last_wr) { init_done_reg := True }
  io.init_done := init_done_reg

  /*** dump 串行化查询（D9/G2：一次一个，旁路与读回统一出口同序） ***/
  val dump_event = Stream(UInt(addrW bits))
  if (dumpEn) {
    val dump_addr      = io.dump.payload(ptrW - 1 downto idxW)
    val dump_index     = io.dump.payload(0, idxW bits)
    val dump_hit_p     = dump_addr === primary_addr
    val dump_hit_b     = dump_addr === backup_addr
    val dump_pending   = (dump_hit_p && primary_inflight) || (dump_hit_b && backup_inflight)
    val dump_bypass    = (dump_hit_p || dump_hit_b) && !dump_pending
    val dump_busy      = RegInit(False)
    io.dump.ready := !dump_busy
    val dump_fire      = io.dump.fire
    val dump_addr_cap  = Reg(UInt(addrW bits)) init (0)
    val dump_index_cap = Reg(UInt(idxW bits)) init (0)
    when(dump_fire) { dump_addr_cap := dump_addr; dump_index_cap := dump_index }
    // RAM 读路径：pending 保持到 fire
    val dump_rd_pending = RegInit(False)
    when(dump_fire && !dump_bypass) { dump_rd_pending := True } elsewhen (dump_event.fire) { dump_rd_pending := False }
    dump_event.valid   := dump_rd_pending
    dump_event.payload := dump_addr_cap
    val dump_rd_done   = Delay(dump_event.fire, 3, init = False)
    val dump_index_d   = Delay(dump_index_cap, 3)
    // 旁路路径：打一拍与读回统一出口
    val dump_bypass_d   = RegNext(dump_fire && dump_bypass, False)
    val dump_bypass_val = RegNext(dump_hit_p ? primary_bitmap(dump_index) | backup_bitmap(dump_index))
    when(dump_rd_done || dump_bypass_d) { dump_busy := False } elsewhen (dump_fire) { dump_busy := True }
    io.dumpRsp.valid   := dump_rd_done || dump_bypass_d
    val dump_ram_data  = if (dualRamEn) ram1.io.rdata.payload else ram0.io.rdata.payload
    // RAM 读回 OR 上响应拍仍承接该地址的 buffer 位（fetch 窗口内 cmpl 命中只置 buffer 不写 RAM）
    val dump_buf_hit_p = dump_addr_cap === primary_addr
    val dump_buf_hit_b = dump_addr_cap === backup_addr
    val dump_buf_bit   = dump_buf_hit_p ? primary_bitmap(dump_index_d) | (dump_buf_hit_b ? backup_bitmap(dump_index_d) | False)
    io.dumpRsp.payload := dump_rd_done ? (dump_ram_data(dump_index_d) | dump_buf_bit) | dump_bypass_val
  } else {
    dump_event.valid   := False
    dump_event.ready   := False
    dump_event.payload := 0
  }

  /*** 读仲裁（lowerFirst=低 index 高优先级；dump 末位最低） ***/
  val dump_sources = if (dumpEn) Seq(dump_event) else Seq()
  if (dualRamEn) {
    // RAM0 仅 fetch（双源 lowerFirst）；RAM1：init > cmpl > clear > dump
    val fetch_cmd = StreamArbiterFactory().lowerFirst.transactionLock.on(Seq(primary_read_event, backup_read_event))
    fetch_cmd.toFlow <> ram0.io.rcmd
    val rd_cmd1 = StreamArbiterFactory().lowerFirst.transactionLock.on(Seq(init_read, cmpl_event, clr_read) ++ dump_sources)
    rd_cmd1.toFlow <> ram1.io.rcmd
  } else {
    // 单 RAM：init > cmpl > primary > backup > dump
    val rd_cmd = StreamArbiterFactory().lowerFirst.transactionLock.on(Seq(init_read, cmpl_event, primary_read_event, backup_read_event) ++ dump_sources)
    rd_cmd.toFlow <> ram0.io.rcmd
  }

  /*** 读回标记与写回（写源源自同一 RAM 读口串行读回，不同拍） ***/
  val cmpl_valid_mem_read  = Delay(cmpl_event.fire, 3, init = False)
  val cmpl_index_oh_update = Delay(cmpl_index_oh, 3)
  // 写地址：各写源 fire 地址先 mux 再共享一级 Delay（省多份地址延迟寄存器）
  val wr_addr_fire = if (dualRamEn) {
    cmpl_event.fire ? cmpl_event.payload | (clr_read.fire ? clr_read.payload | init_read.payload)
  } else {
    cmpl_event.fire ? cmpl_event.payload | (primary_read_event.fire ? primary_read_event.payload | (backup_read_event.fire ? backup_read_event.payload | init_read.payload))
  }
  val wr_waddr = Delay(wr_addr_fire, 3)

  if (dualRamEn) {
    // 镜像写：cmpl RMW 置位 / clear 写 0 / init 写 0，两份 RAM 同写（D7）
    val wen_mux   = cmpl_valid_mem_read || clr_rd_done || init_rd_done
    val wdata_mux = cmpl_valid_mem_read ? (cmpl_index_oh_update | ram1.io.rdata.payload) | B(0, ramDataWidth bits)
    ram0.io.wen := wen_mux; ram0.io.waddr := wr_waddr; ram0.io.wdata := wdata_mux
    ram1.io.wen := wen_mux; ram1.io.waddr := wr_waddr; ram1.io.wdata := wdata_mux
    io.release.valid := clr_rd_done
  } else {
    // 单 RAM：cmpl RMW 置位 / fetch 整 entry 写 0 / init 写 0
    val fetch_wen = primary_fire_d3 || backup_fire_d3
    when(cmpl_valid_mem_read) {
      ram0.io.wen := True; ram0.io.waddr := wr_waddr; ram0.io.wdata := cmpl_index_oh_update | ram0.io.rdata.payload
    } elsewhen (fetch_wen) {
      ram0.io.wen := True; ram0.io.waddr := wr_waddr; ram0.io.wdata := B(0, ramDataWidth bits)
    } elsewhen (init_rd_done) {
      ram0.io.wen := True; ram0.io.waddr := wr_waddr; ram0.io.wdata := B(0, ramDataWidth bits)
    } otherwise {
      ram0.io.wen := False; ram0.io.waddr := 0; ram0.io.wdata := 0
    }
    io.release.valid := rotate_primary || rotate_backup
  }
  io.release.payload := U(ramDataWidth, log2Up(ramDataWidth + 1) bits)

  /*** buffer 装载（轮换拍保留命中位：depth=2 时 incoming==旧地址寄存器，命中即 incoming，保留防丢；depth≥3 轮换拍命中旧地址属契约外自然清 0；非轮换拍 OR 累积 cmpl 命中与 fetch 读回，装载守卫防重叠） ***/
  when(rotate_primary) {
    primary_bitmap := (io.cmpl.valid && cmpl_hit_primary) ? cmpl_index_oh | B(0, ramDataWidth bits)
  } otherwise {
    primary_bitmap := primary_bitmap |
      ((io.cmpl.valid && cmpl_hit_primary) ? cmpl_index_oh | B(0, ramDataWidth bits)) |
      ((primary_read_finished && (primary_addr === primary_fetch_addr)) ? ram0.io.rdata.payload | B(0, ramDataWidth bits))
  }
  when(rotate_backup) {
    backup_bitmap := (io.cmpl.valid && cmpl_hit_backup) ? cmpl_index_oh | B(0, ramDataWidth bits)
  } otherwise {
    backup_bitmap := backup_bitmap |
      ((io.cmpl.valid && cmpl_hit_backup) ? cmpl_index_oh | B(0, ramDataWidth bits)) |
      ((backup_read_finished && (backup_addr === backup_fetch_addr)) ? ram0.io.rdata.payload | B(0, ramDataWidth bits))
  }

  /*** avail 输出：头阻塞 valid + 双 RAM 清理上限反压（D6）+ 末级 Flow 输出级（D15） ***/
  val stall_clear = if (dualRamEn) (clr_full && io.init_done) else False
  avail_tmp.valid := (sel_primary ? primary_bitmap(bit_index) | backup_bitmap(bit_index)) && (!stall_clear)
  bit_index := bit_index + U(avail_tmp.fire)
  avail_tmp.m2sPipe() <> io.avail
}

object BitMapApp extends App {
  val cfg = SpinalConfig(nameWhenByFile = false, genLineComments = true, mergeSyncProcess = false)
  cfg.generateSystemVerilog(new BitMap(BitMapConfig(1024, 16))).printPruned()
  cfg.generateSystemVerilog(new BitMap(BitMapConfig(1024, 16, dualRamEn = true, dumpEn = true)))
}