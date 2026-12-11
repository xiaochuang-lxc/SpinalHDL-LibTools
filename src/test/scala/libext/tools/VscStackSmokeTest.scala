package libext.tools

import org.scalatest.funsuite.AnyFunSuite
import tb.vsc._
import tb.vsc.model._
import tb.vsc.ConstraintDsl._
import tb.vsc.randomizer.RandState
import tb.vsc.coverage._

/**
 * vsc 栈升级验收冒烟（非 DUT 用例）：验证本仓库升级到 Scala 2.13.16 / SpinalHDL 1.15.0 +
 * SpinalHDL-TB(dev@0b135ce) 子模块后，tb.vsc 约束随机（Z3 求解）与功能覆盖率端到端可用。
 * 写法遵循 spinal-tb-reference §T7 红线：===/=!=、无 %、dist 与 ifThen 分块、randomize 返回值必 assert。
 */
class VscStackSmokeTest extends AnyFunSuite {

  case class SmokeTx(v: Int, align: Int) extends tb.Transaction

  // 约束随机对象：16-bit 值 dist 分档 + 对齐开关（ifThen 独立分块）
  class SmokeStim extends RandObj {
    val v = rand(16, "v")
    val alignEn = randBool("alignEn")
    // 权重推导：:= 按每值计（LRM），区间用 :/ 均分——zero 20%、small 30%、mid 40%、large 10%，
    // 400 样本各 bin 期望 ≥10 命中，cross 稀疏 bin (small,yes) 期望 ~6，goal 100 可达
    constraint("c_dist") { v.dist(0 := 20, (1, 15) :/ 30, (16, 255) :/ 40, (256, 65535) :/ 10) }
    constraint("c_align") { alignEn.dist(0 := 3, 1 := 1); ifThen(alignEn === 1) { stmt((v & 3) === 0) } }
  }

  // 功能覆盖率组：值域分档 × 对齐 cross，(0,unaligned) 不可达组合 ignore
  class SmokeCg extends CoverGroup[SmokeTx](CoverageOptions(goal = 100)) {
    val data = coverpoint("data", _.v, domain = Some((0, 65535)),
      bins = Seq(BinVal("zero", 0), BinRange("small", 1, 15), BinRange("mid", 16, 255), BinRange("large", 256, 65535)))
    val align = coverpoint("align", _.align, domain = Some((0, 1)),
      bins = Seq(BinVal("yes", 1), BinVal("no", 0)))
    val x = cross("data_x_align", Seq(data, align),
      ignoreFilters = Seq(binsof(data).intersect(0, 0) && binsof(align).intersect(0, 0)))
  }

  test("vsc 约束随机 Z3 求解 + CoverGroup 覆盖率闭环") {
    val stim = new SmokeStim
    stim.setRandState(RandState(42L))
    val cg = new SmokeCg

    var alignedSeen = 0
    var n = 0
    while (n < 400) {
      assert(stim.randomize()) // UNSAT 即失败（§T7.2）
      val v = stim.v.value.toInt
      val en = stim.alignEn.value.toInt
      // 约束兑现检查：alignEn=1 时必 4 对齐（无 % 位与判定）
      if (en == 1) { assert((v & 3) == 0); alignedSeen += 1 }
      cg.sample(SmokeTx(v, en))
      n += 1
    }
    assert(alignedSeen > 0, "alignEn=1 分支未被求解命中，样本失效")

    val report = cg.report
    println(report)
    assert(cg.getCoverage >= 90.0, s"覆盖率不足: ${cg.getCoverage}%")
    assert(cg.goalReached, "goalReached 未达标")

    // 可复现性：两个 fresh 对象设同一 RandState，首笔求解值逐位一致（§T7.2 同种子+同结构⇒序列一致）
    val repA = new SmokeStim
    val repB = new SmokeStim
    repA.setRandState(RandState(42L))
    repB.setRandState(RandState(42L))
    assert(repA.randomize() && repB.randomize())
    assert(repA.v.value == repB.v.value)
    assert(repA.alignEn.value == repB.alignEn.value)
  }
}
