package libext.fifo
import spinal.core._
import spinal.lib._
import libext.memext._

/**
 * Channel Config Interface
 * @param fifoDepth
 * @param channelNum
 */
case class MultiCahnnelConfig(fifoDepth:Int,channelNum:Int) extends Bundle{
  val ch_id= UInt(log2Up(channelNum) bits)
  val base=UInt(log2Up(fifoDepth) bits)
  val end=UInt(log2Up(fifoDepth) bits)
}

case class FifoChannel(fifoDepth:Int,channelNum:Int,channelId:Int) extends Component{
  val io=new Bundle{
    val push_ptr=master(Stream(UInt(log2Up(fifoDepth) bits)))
    val pop_ptr = master(Stream(UInt(log2Up(fifoDepth) bits)))
    val cfg=slave(Flow(MultiCahnnelConfig(fifoDepth = fifoDepth, channelNum = channelNum)))
  }
  noIoPrefix()
  val push_ptr= Reg(UInt(log2Up(fifoDepth) bits))
  val pop_ptr = Reg(UInt(log2Up(fifoDepth) bits))
  val entry_cnt= Reg(UInt(log2Up(fifoDepth)+1 bits))
  val channel_cfg_base=Reg(UInt(log2Up(fifoDepth) bits))
  val channel_cfg_end=Reg(UInt(log2Up(fifoDepth) bits))
  // cfg interface process
  when(io.cfg.valid){
    channel_cfg_base:=io.cfg.base
    channel_cfg_end:=io.cfg.end
  }
  //push interface process
  when(io.cfg.valid){
    push_ptr:=io.cfg.base
  } elsewhen(io.push_ptr.fire){
    when(push_ptr===channel_cfg_end){
      push_ptr:=channel_cfg_base
    } otherwise{
      push_ptr:=push_ptr+1
    }
  }
  //pop interface procesee
  when(io.cfg.valid){
    pop_ptr:=io.cfg.base
  }elsewhen(io.pop_ptr.fire){
    when(pop_ptr===channel_cfg_end){
      pop_ptr:=channel_cfg_base
    }otherwise{
      pop_ptr:=pop_ptr+1
    }
  }
  //entry cnt process
  when(io.cfg.valid){
    entry_cnt:=io.cfg.end.expand-io.cfg.base+1
  }otherwise{
    entry_cnt:=entry_cnt-io.push_ptr.fire.asUInt +io.pop_ptr.fire.asUInt
  }
  //full process
  val full=RegInit(False)
  when(io.push_ptr.fire && io.pop_ptr.fire){
    full:=full
  }elsewhen(io.push_ptr.fire){
    full:=entry_cnt===1
  }elsewhen(io.pop_ptr.fire){
    full.clear()
  }
  //empty process
  val empty=RegInit(True)
  when(io.push_ptr.fire && io.pop_ptr.fire){
    empty:=empty
  }elsewhen(io.push_ptr.fire){
    empty.clear()
  }elsewhen(io.pop_ptr.fire){
    empty:=entry_cnt===(channel_cfg_end.expand-channel_cfg_base)
  }
  //port assignment
  io.push_ptr.valid:= !full
  io.push_ptr.payload:=push_ptr
  io.pop_ptr.valid:= !empty
  io.pop_ptr.payload:=pop_ptr
}
case class MultiChannelFifoPort[T <: Data](dataType: HardType[T],channelNum:Int) extends Bundle {
  val ch_id=UInt(log2Up(channelNum) bits)
  val ctxt=dataType()
}
case class MultiChannelFifo[T <: Data](dataType: HardType[T],depth:Int,channelNum:Int) extends Component{
  val io=new Bundle{
    val full=out Bits(channelNum bits)
    val push=slave(Stream(MultiChannelFifoPort(dataType = dataType, channelNum = channelNum)))

    val pop=master(Stream(MultiChannelFifoPort(dataType = dataType, channelNum = channelNum)))

    val cfg=slave(Flow(MultiCahnnelConfig(fifoDepth = depth, channelNum = channelNum)))
  }
  noIoPrefix()
  //memory Inst
  val mem=Mem(dataType,depth)
  //channel inst
  val channels=for(index <- 0 until channelNum) yield FifoChannel(fifoDepth = depth, channelNum = channelNum, channelId = index)
  channels.zipWithIndex.foreach{case(channel,id)=>{
    channel.io.cfg.valid:=io.cfg.valid && io.cfg.ch_id===id
    channel.io.cfg.payload:=io.cfg.payload
  }}
  //full assignment
  io.full:=channels.map(!_.io.push_ptr.valid).asBits()
  //fifo push
  val channel_push=channels.map(_.io.push_ptr)
  val channel_sel=StreamMux(select = io.push.ch_id,inputs = channel_push)
  mem.write(address = channel_sel.payload,data = io.push.ctxt,enable = io.push.fire)
  io.push.ready:=channel_sel.valid
  channel_sel.ready:=io.push.valid
  //fifo pop
  val channel_pop=channels.map(_.io.pop_ptr)
  val read_cmd_arbiter=StreamArbiterFactory().roundRobin.transactionLock.build(channel_pop(0).payloadType,channel_pop.length)
  read_cmd_arbiter.io.inputs<>Vec(channel_pop)
  val read_cmd=read_cmd_arbiter.io.output
  val read_resp= mem.streamReadWithLinkedDataEnhanced(read_cmd=read_cmd,linkedData = read_cmd_arbiter.io.chosen)
  io.pop arbitrationFrom(read_resp)
  io.pop.ch_id:=read_resp.linked
  io.pop.ctxt:=read_resp.value
}
object MultiChannelFifoApp extends App{
  SpinalSystemVerilog(MultiChannelFifo(UInt(8 bits),1024,16))
}