package libext.CsaCountOne
import javafx.stage.Stage
import spinal.core._
import spinal.lib._

import scala.collection.mutable.ArrayBuffer
/** ********************************************************************************************************
 * clase class
 * *********************************************************************************************************/
case class CsaNto3(dataWidth:Int,inputNum:Int) extends Component{
  val io=new Bundle{
    val data_in=Vec(in(Bits(dataWidth bits)),inputNum)
    val data_out0=out Bits(dataWidth bits)
    val data_out1=out Bits(dataWidth+1 bits)
    val data_out2=out Bits(dataWidth+2 bits)
  }
  noIoPrefix()
  val lut_tbl=Vec((0 until 1 << inputNum).map(v=>B(BigInt(v).bitCount,3 bits)))
  for (bitIndex <- 0 until dataWidth){
    val col_bits=io.data_in.map(_(bitIndex)).asBits().asUInt
    val col_bit_sum=lut_tbl.read(col_bits)
    (io.data_out2(2+bitIndex),io.data_out1(1+bitIndex),io.data_out0(bitIndex)):=col_bit_sum
  }
  io.data_out1(0):=False
  io.data_out2(1 downto 0):=0
}
case class CsaCountOne(bitNum:Int) extends Component{
  val io = new Bundle {
    val data_in = in Bits (bitNum bits)
    val count_ones=out UInt(log2Up(bitNum)+1 bits)
  }
  noIoPrefix()
  /** ********************************************************************************************************
   * Layer0
   * *********************************************************************************************************/
  val layer0CsaNum=(bitNum+5)/6
  val layer0_result=Vec(Bits(3 bits),layer0CsaNum)
  val layer0_input=io.data_in.subdivideIn(6 bits,strict = false)
  val layer0_csa=layer0_input.map(input=>CsaNto3(1,input.getBitsWidth))
  (layer0_input,layer0_csa).zipped.foreach((input,inst)=>inst.io.data_in.assignFromBits(input))
  (layer0_result,layer0_csa).zipped.foreach((output,inst)=>output:=inst.io.data_out2(2)##inst.io.data_out1(1)##inst.io.data_out0(0))
  /** ********************************************************************************************************
   * Next Layer
   * *********************************************************************************************************/
  var stage = 0
  var input_seq:ArrayBuffer[Bits]=new ArrayBuffer[Bits]()++layer0_result.toIndexedSeq
  val resultBuffer=ArrayBuffer[Bits]()
  while (input_seq.length!=3){
    input_seq=input_seq.sortWith(_.getBitsWidth<_.getBitsWidth)
    stage=stage +1
    val csaNum=if(input_seq.size<=6) 1 else if(input_seq.size%6>3) input_seq.size/6+1 else input_seq.size/6
    println(f"stage $stage need $csaNum input_seq size:${input_seq.size},max bit Size:${input_seq.last.getBitsWidth}")
    for (index <- 0 until csaNum){
      val csa=CsaNto3(dataWidth=input_seq(5 min (input_seq.size-1)).getBitsWidth,inputNum=6 min input_seq.size) setName(f"csa_stage${stage}_$index")
      for (index <- 0 until csa.inputNum){
        csa.io.data_in(index):=input_seq(0).resized
        input_seq.remove(0)
      }
      resultBuffer.append(csa.io.data_out2,csa.io.data_out1,csa.io.data_out0)
    }
    input_seq ++= resultBuffer
    resultBuffer.clear()
  }
  val result=input_seq.map(_.resize(log2Up(bitNum)+1).asUInt)
  val sum=result.reduce(_^_)
  val c=(result(0)&result(1))|(result(0)&result(2))|(result(1)&result(2))
  io.count_ones:=sum+(c(0,c.getBitsWidth-1 bits)##False).asUInt

}
object CsaCountOneApp extends App{
  SpinalSystemVerilog(CsaCountOne(1024))
}