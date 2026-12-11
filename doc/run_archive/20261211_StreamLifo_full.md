# StreamLifo 运行归档 — full 全量回归（修复后 R2 主体，附 R3/R4 收敛轮）

## 运行标识

| 字段 | 内容 |
|------|------|
| 日期 | 2026-12-11 |
| 运行名 | StreamLifo full（22 test / 23 doSim 一次性全量，含 smoke+nightly+观测项） |
| 级别 | nightly 全量（计划 §7 nightly 集 ∪ smoke 集 ∪ T-O1；尚缺签核要求的角配置**随机**全扫） |
| 目的 | 修复后独立完整轮验证——确认无遗留缺陷、跨进程可复现；本文主体表格为 **R2**，R3/R4 收敛轮见下方「追加收敛轮次」 |
| 用例集 | T-D0~T-D7（8）、T-R1 seeds1-8（8）、T-C1 四角（4）、T-N1、T-O1 = 22 test |

## 配置与种子

| 项 | 值 |
|----|----|
| DUT 配置 | (8,2) 主；(8,3)/(8,4)/(16,2)/(2,2) 角；T-D4 内含 (8,2)+(8,4) 两段 |
| seed | doSim seed 同 smoke/nightly（T_D0=1…T_O1=13）；T-R1 `setRandState(RandState(N))`，N=1..8 |
| TB 子模块 | `third_party/SpinalHDL-TB` @ `0b135ce`（dev） |
| 平台代码状态 | nightly 修复后（`StreamLifoTest.scala` T-D3/cornerSkeleton 固定笔数、`StreamLifoSimEnv.scala` 守恒基线），与本日前一轮 rerun 同一份代码 |

## 执行命令（逐字可复制）

```bash
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools
./run_lifo_tests.sh full        # 脚本已固化 full 模式（22 例逐例独立 sbt 进程）
```

## 结果

**22/22 全 PASS，零断言违例，零 watchdog。**

| 用例 | 结果 | 关键指标（本轮真实日志） |
|------|------|-------------------------|
| T-D0 smoke 基本LIFO | PASS | 3/3/3，cycles=18 |
| T-D1 满空边界当拍反压 | PASS | 8/8/8，cycles=38（满拍 4 次零 fire、空拍 6 次零 fire） |
| T-D2 occ1同拍槽复用旧值弹出 | PASS | 3/3/3，reuseCnt≥1 |
| T-D3 中间水位同拍与边界判定表 | PASS | 12/12/12，CV 95.83% |
| T-D4 在途窗口定向S2S3S4 | PASS | (8,2) 9/9/9；(8,4) pushFire=8 cmdFire=7 rsp=7 残余=1，inflight bins `0=6 3=1 4=1` |
| T-D5 稳态吞吐零气泡 | PASS | 78/78/78，rsp 图案 00111111，64 拍双 fire 率 1.0 |
| T-D6 中途复位废弃在途 | PASS | pushFire=5 cmdFire=2 rsp=1 残余=0（Δ 守恒），rstInflightCnt≥1 |
| T-D7 生成产物readFirst形态 | PASS | mem 读在写前且同 always 块 |
| T-R1 seeds 1..8 | **8/8 PASS** | 逐 seed `coverage=100.0% goalReached=true`（下表） |
| T-C1 depth2 N2 / depth8 N3 / depth8 N4 / depth16 N2 | **4/4 PASS** | 6/6/6、13/13/13、13/13/13、21/21/21；CV 80.21% / 78.13% / 81.25% / 80.21% |
| T-N1 非法参数elaboration拒绝 | PASS | 4 组非法配置均 `IllegalArgumentException`（`readLatency must be >= 2 (block RAM region)` / `depth must be power of 2`） |
| T-O1 X态观测iverilog | PASS（观测项） | Icarus 后端可用；valid=0 拍 payload 读值 `0x90a1`（与上一轮同值——同 seed 下 Icarus X 填充亦确定） |

### T-R1 覆盖率与**跨进程可复现性**（本轮 vs 前一轮 nightly）

| seed | cycles | pushFire | cmdFire | coverage | goalReached | 与前轮一致 |
|------|--------|----------|---------|----------|-------------|-----------|
| 1 | 6040 | 2504 | 2497 | 100.0% | true | ✅ 逐值相同 |
| 2 | 6681 | 2502 | 2498 | 100.0% | true | ✅ |
| 3 | 6540 | 2503 | 2498 | 100.0% | true | ✅ |
| 4 | 6998 | 2500 | 2500 | 100.0% | true | ✅ |
| 5 | 6339 | 2504 | 2497 | 100.0% | true | ✅ |
| 6 | 4903 | 2504 | 2497 | 100.0% | true | ✅ |
| 7 | 5635 | 2500 | 2500 | 100.0% | true | ✅ |
| 8 | 4018 | 2504 | 2497 | 100.0% | true | ✅ |

→ **vsc 复现性实证**：固定 `RandState(seed)` + 不变 RandObj 结构（五档 dist 块 enabled 开关）使 8 个 seed 的 soak 周期数/双端 fire 数在**两个独立 sbt 进程轮次**间逐值相同；`doSim(name, seed)` 后端侧同样可复现。计划 §4 四要素中的「复现命令」条目据此闭环。

## 覆盖率摘要

- goal 判据（仅 T-R1）：**8/8 seed 100.0% / goalReached=true**；核心 cross `fire_x_occCls` 合法 8 组合全命中，4 结构不可达组合 ignored，illegal 拦截零触发。
- 定向/角配置例覆盖率 59.7%~95.8%，仅记录不判达标（计划 §4 划分）。

## 证据索引

| 类型 | 路径 |
|------|------|
| runner 日志（22 份） | `simWorkspace/logs/runner_<用例名>.log`（本轮覆盖同名前轮日志） |
| 平台内部日志 | `simWorkspace/logs/StreamLifo_<case>.log`（含 `cg.report` 三级明细） |
| 波形 | 工作区 `simWorkspace/StreamLifoSimEnv/` 仅留最近一次（每次编译重置）；本轮无新失败，无需波形定位。**已留副本的可复核证据**：`doc/debug_archive/wave/`（4 份 FST：T_D1/T_D6 分区实证 + T_D_DIAG1/2 缺陷复现）与 `doc/debug_archive/wawk/`（4 份程序），见前两份修复归档 |
| 前序修复归档 | `doc/debug_archive/20261211_StreamLifo_smoke-td4-assert-and-tr1-cross-denominator.md`、`20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md` |

## 追溯回填

追溯矩阵 21 行结果不变（本轮为同代码全量复跑，作为收敛轮次证据）；`doc/verif_plan/StreamLifo.md` §7「当前达成状态」判据 4 由「未达成（1 轮）」→（R2 后）「修复后连续 2 轮无新缺陷」→（R3/R4 后）**轮次要求达标（3 轮全量回归无新 bug）**，但签核级用例集尚未完整（见「结论与后续」），故不据此宣称签核。

## 异常与修复

本轮无新异常。历史 6 项失败（3 项 smoke + 3 项 nightly）全部为 DV 侧缺陷并已闭环，见上列两份修复归档；**DE 提案：无**（波形证据 W1/W2 已排除 main RTL 嫌疑，用户无需裁决）。

## 追加收敛轮次（同日，判据 4 用）

命令与本归档逐字相同（`./run_lifo_tests.sh full`），平台与 RTL 代码自 R2 起**未改动**（无新缺陷即无改动），故每轮都是独立 sbt 进程的全量复跑：

| 轮次 | 结果 | 与本文主体（R2）的逐值一致性 |
|------|------|------------------------------|
| R3 | **22/22 PASS**，零断言违例、零 watchdog | **完全一致**：T-R1 八 seed 的 cycles/pushFire/cmdFire 逐项相同（6040/2504/2497、6681/2502/2498、6540/2503/2498、6998/2500/2500、6339/2504/2497、4903/2504/2497、5635/2500/2500、4018/2504/2497），`coverage=100.0% goalReached=true` 8/8；定向例指标亦逐项相同（T-D0 3/3/3 cycles=18、T-D1 8/8/8 cycles=38、T-D2 3/3/3、T-D3 12/12/12 CV 95.83%、T-D4 (8,2) 9/9/9 与 (8,4) 8/7/7 残余=1 CV 84.58%、T-D5 78/78/78 CV 87.71%、T-D6 5/2/1 残余=0、T-C1 四角 6/13/13/21、T-N1 四条 require 消息、T-O1 payload=0x90a1） |
| R4 | **22/22 PASS**，零断言违例、零 watchdog | **完全一致**（八 seed 逐项同上表，`coverage=100.0% goalReached=true` 8/8；T-O1 payload 仍 `0x90a1`）。为消除「轮次」口径争议而追加：R2+R3 只有 2 轮属全量，判据 4 字面要求连续 3 轮全量回归 |

收敛曲线（bug 发现率）：首轮 smoke 3 项缺陷 → 首轮 nightly 3 项缺陷 → R2/R3/R4 三轮全量 + 一次定向 rerun **共 0 新缺陷**，三轮逐值一致。

控制台汇总留存：`doc/run_archive/logs/20261211_StreamLifo_full_round3.log`、`doc/run_archive/logs/20261211_StreamLifo_full_round4.log`（`simWorkspace/logs/runner_*.log` 会被下一轮同名覆盖，留存件为不受覆盖的轮次证据；R2 为本文主体表格，未单独留存控制台件）。

## 结论与后续

- **支持结论**：StreamLifo 验证平台与用例集达到 nightly 全绿；协议契约（当拍反压、精确 N 拍延迟、严格 LIFO、同拍槽复用、复位废弃在途）在 (8,2)/(8,3)/(8,4)/(16,2)/(2,2) 上均无违例；vsc 约束随机 + 功能覆盖率闭环可用且**跨进程可复现**。
- **判据 4 轮次达标**：修复后连续 3 轮全量回归（R2/R3/R4，各 22 例）零新缺陷，且逐值可复现。**但不宣称签核**：签核级用例集本身仍不完整——角配置 `(2,2)/(16,2)` 只有定向而无随机 soak、T-R1 seed 集仍为 8（计划要求签核扩至 16）。扩展用例集落地后，收敛轮次需从新用例集重新起算。
- 后续：① 若要签核，增补 `T-R1@(2,2)/(16,2)` 随机样本并对 T-C1 加 soak 段，再把 seeds 扩至 16，然后按新用例集跑连续 3 轮；② T-O1 观测到的「!valid 期 payload 随机值」已回填 `doc/design/StreamLifo.md` §8（2026-12-11，含实证值）；③ 代码覆盖率（SpinalSim 后端能力未核实）仍是缺口，见计划 §8 R-6。

> 注：R3/R4 与本文主体（R2）同代码、同命令，因逐值确定性，归档中的指标与最新日志一致（已逐项核对）。
