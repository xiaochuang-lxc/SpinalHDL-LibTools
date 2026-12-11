# StreamLifo smoke 首轮失败修复归档（T-D4 / T-R1）

| 字段 | 内容 |
|------|------|
| 日期 | 2026-12-11 |
| 模块 | `libext.fifo.StreamLifo`（DV 侧 test 平台，vsc 重规划后首跑） |
| 失败现象 | ① T-D4 首轮 `FAILED: 9 did not equal 10`；② T-D4 的 N=4 段 `0 was not greater than 0`，`inflightBins=HashMap(0->4, 1->1)`；③ T-R1 seed=1 首轮 `goalReached` 未达标，`coverage=95.8%`，cross `fire_x_occCls` 仅 66.7%（8/12） |
| 改动类型 | **DV（test 侧）全部**；无 DE 改动 |
| DE 用户决策结果 | **N/A**——三项根因均在 test 侧/库语义假设，main RTL 未被改动 |
| 后续归档 | 边界契约波形实证见 `doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md` 证据 1（同一平台、同一 DUT 配置，用于排除 DUT 侧） |
| 证据类型声明 | ①② 的判据链 = checker 逐拍断言零失配 + 覆盖率账本 bins 实值，**未单独做 wawk 波形实证**（① 为期望常量算术错误，不涉及时序争议）；③ 的依据 = TB 源码核实（`CrossModel.scala:92-121`）+ 4 组合不可达性由 spec R1/R2 当拍语义推得——该前提现由同平台同配置的波形实证覆盖：nightly 证据 1（`push_fire at full:0 cmd_fire at empty:0`）与证据 5（31 个 `valid&&!ready` 拍全部 occ==depth、`fireAtFull=0`），FST 副本留存于 `doc/debug_archive/wave/`；上述前提的**逐拍波形图**见 nightly 修复归档证据 1 内嵌两图（满拍零 `push_fire`、空拍零 `cmd_fire`）与证据 5 内嵌图（满态 `valid&&!ready` 连续拍），均由 spinal-wawk-debug skill 固化脚本 `scripts/verify_wavedrom.py` 做过与真实输出的逐值校验（ALL MATCH）|

## 根因与改动

### 缺陷 ①：test 断言算术笔误（不是 DUT 失配）

`src/test/scala/libext/fifo/StreamLifoTest.scala`（T-D4，L148）
S2 段 3 笔 cmd + S3 段 1 笔 + S4 段 5 笔 = **9**，原断言写 10：

```scala
// 改前
assert(dut.totalCmdFire == 10 && dut.totalRsp == 10, ...)
// 改后
assert(dut.totalCmdFire == 9 && dut.totalRsp == 9, "S2(3)+S3(1)+S4(5) 全部 cmd/rsp 一一对应")
```

判据链：逐拍 checker 全程零失配（occupancy 账本、值精确、延迟精确 N 拍），说明 9 笔 cmd/rsp 一一对应关系本身成立，仅期望常量写错。

### 缺陷 ②：在途 bin 激励不足（§P7 空洞三分类之「激励不足」）

`src/test/scala/libext/fifo/StreamLifoTest.scala`（T-D4 N=4 段，L150-167）
覆盖计数 `inflightBins` 显示 push fire 时刻在途 cmd 只有 0/1 → `[2,N-1]` 与 `inf=N` bin 零命中。原激励每次 push 前都已等到 rsp 返回。修正为**先连发 cmd 堆积在途**，再在窗口内 push：

```scala
// 改后序列（N=4）
dut.pushN(6, 0x31)
dut.driveCycle(None, true)                       // E1 弹（due E5）
dut.driveCycle(None, true)                       // E2 弹（due E6）
dut.driveCycle(None, true)                       // E3 弹（due E7）
val (pf3, _) = dut.driveCycle(Some(0x60), true)  // E4 同拍第 4 弹 + push → 在途=4 命中 N bin
val (pf4, _) = dut.driveCycle(Some(0x61), false) // E5 push：首笔已 dequeue → 在途=3 命中 [2,N-1]
dut.cmdN(3)
```

要点：checker 内 rsp dequeue 先于 cmd enqueue 先于 push 采样，故 E4 取「同拍 cmd+push」而 E5 取「纯 push」——bin 语义（含同拍）在 `StreamLifoSimEnv.scala` L121 注释成文。

**未采用 ignore 凑达标**：该 bin 可达，属激励不足，按 §P7 应改激励。

### 缺陷 ③：vsc `illegalFilters` 不排除 cross 分母（库语义假设错误）

`src/test/scala/libext/fifo/StreamLifoRandom.scala`（`xFire`，L82-87）
按 TB dev@0b135ce `CrossModel.scala:92-121` 源码核实：`illegalFilters` 仅命中时抛 `IllegalBinException`，**不从分母剔除**；剔除分母的是 `ignoreFilters`。4 个结构不可达组合（沿前快照语义：空拍 `cmd.ready=0` → `(empty,·,1)` 不可能；满拍 `push.ready=0` → `(full,1,·)` 不可能）留在分母即永远无法 100%。

```scala
// 改前
val xFire = cross("fire_x_occCls", Seq(cpOccCls, cpPush, cpCmd), illegalFilters = illegalCombos)
// 改后（双声明：ignore 排分母 + illegal 拦截万一出现）
val xFire = cross("fire_x_occCls", Seq(cpOccCls, cpPush, cpCmd),
  ignoreFilters = illegalCombos, illegalFilters = illegalCombos)
```

红线自查：这不是「乱加 ignore 凑达标」——4 组合的不可达性由 spec R1/R2 当拍语义决定，且与 checker 断言（`StreamLifoSimEnv.scala` L94-95 空拍/满拍 illegal fire）双保险；已在计划 `doc/verif_plan/StreamLifo.md` §5 与签核判据把口径由「合法 10 组合」改为「合法 8 组合」并写明评审理由。同步修正计划文档中 `x_fire` 组合数与 R-7 风险项闭环。

## 改后验证结果（真实运行）

| 用例 | 结果 | 关键指标 |
|------|------|---------|
| T-D4 在途窗口定向S2S3S4 | **PASS** | 9/9/9 一一对应；N=4 段 `inflightBins` 含 3 与 4 bin（`HashMap(0->.., 2->.., 3->.., 4->..)`） |
| T-R1 seed=1 | **PASS** | `coverage=100.0% goalReached=true`；cross 12 bins = 8 covered + 4 ignored；`reuse=1664`、`lat=2497/2497` |
| T-R1 seed=2..8（nightly） | **全 PASS** | 逐 seed 均 `100.0% / goalReached=true` |
