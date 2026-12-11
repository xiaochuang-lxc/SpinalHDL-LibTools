package libext.fifo

import tb.vsc.{RandObj}
import tb.vsc.ConstraintDsl._
import tb.vsc.model._
import tb.vsc.coverage._

import scala.collection.mutable

/**
 * T-R1 逐拍激励约束对象（vsc 重规划 2026-12-11，API 按 TB dev@0b135ce 源码核实）：
 *  - pushEn/cmdEn 每拍请求；corner/payload 角值注入（0x0000/0xFFFF，ifThen+stmt 顶层）
 *  - 红线（ConstraintDsl.checkNested:70-100 源码核实）：dist 不得嵌进 ifThen/otherwise 体，
 *    故五档占空比谱用五个顶层 dist 约束块 + enabled 独占开关（Randomizer.scala:78 过滤 b.enabled），
 *    epoch 边界调 setBand，而非 randomizeWith 逐拍变约束（结构漂移不利复现）。
 *  - 对象结构固定 ⇒ 同 RandState 求解序列逐位可复现（升级冒烟 20261211 已实证）。
 */
class StreamLifoStim extends RandObj {
  val pushEn  = randBool("pushEn")
  val cmdEn   = randBool("cmdEn")
  val corner  = rand(2, "corner")
  val payload = rand(16, "payload")

  // 角值注入：corner 0=随机值(80%) 1=0x0000(10%) 2=0xFFFF(10%)
  constraint("c_corner") {
    corner.dist(0 := 80, 1 := 10, 2 := 10)
    ifThen(corner === 1) { stmt(payload === 0) }
    ifThen(corner === 2) { stmt(payload === 65535) }
  }

  // 五档占空比谱（权重推导见 doc/verif_plan/StreamLifo.md §4 T-R1 四要素；区间权重 :/ 均分、
  // 单值权重 :=（升级冒烟实证语义），本处全为单值 dist）
  private val bands = mutable.LinkedHashMap[String, RandObj#ConstraintBlockHandle]()
  private def band(name: String)(body: => Unit): Unit = {
    val h = constraint(name)
    h(body)
    bands(name) = h
  }
  band("c_idle") { pushEn.dist(0 := 85, 1 := 15); cmdEn.dist(0 := 85, 1 := 15) } // 低压：长空闲
  band("c_mix")  { pushEn.dist(0 := 30, 1 := 70); cmdEn.dist(0 := 40, 1 := 60) } // 混合：双 fire ≈0.42、S2 窗口富集
  band("c_full") { pushEn.dist(0 := 5, 1 := 95);  cmdEn.dist(0 := 5, 1 := 95) }  // 满压：同拍双 fire/边界 ready 富集
  band("c_push") { pushEn.dist(0 := 10, 1 := 90); cmdEn.dist(0 := 80, 1 := 20) } // 偏 push：逼近满
  band("c_cmd")  { pushEn.dist(0 := 80, 1 := 20); cmdEn.dist(0 := 10, 1 := 90) } // 偏 cmd：逼近空/在途堆积

  def setBand(name: String): Unit = bands.foreach { case (k, h) => h.enabled = (k == name) }
  setBand("c_mix")
}

/** 逐拍采样事务（checker 在 onSamplings 尾部构造，字段全 BigInt 对齐 coverpoint target） */
case class LifoCycleTx(occCls: BigInt, occ: BigInt, pushFire: BigInt, cmdFire: BigInt,
                       inflight: BigInt, rspValid: BigInt) extends tb.Transaction

/**
 * StreamLifo 功能覆盖组（计划 §5 声明契约的实现体）：
 *  - bins 依赖 depth/N，构造期条件声明，退化 bin 不建空 Range（BinFinalizer require lo<=hi 源码核实），
 *    而非 ignoreBins 凑达标（§P5 红线）
 *  - x_fire illegalFilters 与 checker 断言双保险（sample 命中即 IllegalBinException，消息带组类名）
 */
class StreamLifoCg(depth: Int, readLatency: Int)
    extends CoverGroup[LifoCycleTx](CoverageOptions(goal = 100)) {

  // CV-occ：depth=2 退化 [0,1,2] 单值；depth>=4 [0,1,mid,d-1,full]
  private val occBinList: Seq[BinSpec] =
    if (depth == 2)
      Seq(BinVal("occ=0", 0), BinVal("occ=1", 1), BinVal("occ=2(full)", 2))
    else
      Seq(BinVal("occ=0", 0), BinVal("occ=1", 1),
        BinRange("mid", 2, depth - 2), BinVal("d-1", depth - 1), BinVal("full", depth))
  val cpOcc = coverpoint("occ", _.occ, domain = Some((0, depth)), bins = occBinList)

  val cpOccCls = coverpoint("occCls", _.occCls, domain = Some((0, 2)),
    bins = Seq(BinVal("empty", 0), BinVal("mid", 1), BinVal("full", 2)))
  val cpPush = coverpoint("pushFire", _.pushFire, domain = Some((0, 1)),
    bins = Seq(BinVal("off", 0), BinVal("on", 1)))
  val cpCmd = coverpoint("cmdFire", _.cmdFire, domain = Some((0, 1)),
    bins = Seq(BinVal("off", 0), BinVal("on", 1)))

  // CV-fire：12 组合中 4 组合结构不可达（沿前快照语义：空拍 cmdReady=0 → (empty,·,1) 不可能；
  // 满拍 pushReady=0 → (full,1,·) 不可能）。库语义已源码核实（CrossModel.scala:92-121）：
  // illegalFilters 仅命中抛异常不排除分母，故需 ignoreFilters（排分母）+ illegalFilters（万一出现拦截）
  // 双声明——协议禁止组合评审为结构性不可达（非凑达标 ignore，计划 §5 红线备注），合法 8 组合 goal 100%。
  private val illegalCombos = Seq(
    binsof(cpOccCls).intersect(0, 0) && binsof(cpCmd).intersect(1, 1),
    binsof(cpOccCls).intersect(2, 2) && binsof(cpPush).intersect(1, 1))
  val xFire = cross("fire_x_occCls", Seq(cpOccCls, cpPush, cpCmd),
    ignoreFilters = illegalCombos,
    illegalFilters = illegalCombos)

  // CV-inflight：push fire 拍的在途 cmd 数；N=2 退化 [0,1,2]，N>=3 含 [2,N-1]
  private val inflightBins: Seq[BinSpec] =
    if (readLatency <= 2)
      Seq(BinVal("inf=0", 0), BinVal("inf=1", 1), BinVal("inf=2", 2))
    else
      Seq(BinVal("inf=0", 0), BinVal("inf=1", 1),
        BinRange("2..N-1", 2, readLatency - 1), BinVal(s"inf=$readLatency", readLatency))
  val cpInflight = coverpoint("inflight", _.inflight, domain = Some((0, readLatency)),
    bins = inflightBins, iff = _.pushFire == 1)

  // CV-reuse：同拍双 fire 计数（atLeast=1；T-R1 期望千次级）
  val cpReuse = coverpoint("reuse", _ => BigInt(1), domain = Some((0, 1)),
    bins = Seq(BinVal("both", 1)), iff = t => t.pushFire == 1 && t.cmdFire == 1)

  // CV-rsp：rsp.valid 拍计数；延迟/值精确度由 checker 逐笔断言承载（断言即覆盖）
  val cpRsp = coverpoint("rsp", _ => BigInt(1), domain = Some((0, 1)),
    bins = Seq(BinVal("delivered", 1)), iff = _.rspValid == 1)
}
