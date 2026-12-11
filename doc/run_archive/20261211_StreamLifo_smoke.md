# StreamLifo 运行归档 — smoke

## 运行标识

| 字段 | 内容 |
|------|------|
| 日期 | 2026-12-11 |
| 运行名 | StreamLifo smoke（vsc 重规划后首轮平台冒烟） |
| 级别 | smoke |
| 目的 | 验证平台可用性 + P0 核心功能/协议契约（TP-1.1/1.2/2.1/2.2/2.3/3.1/4.1/6.1/6.2/7.2）+ vsc 覆盖率模型首次实跑达标 |
| 用例集 | T-D0 / T-D1 / T-D2 / T-D4 / T-R1 seed=1（计划 §7 smoke 分级） |

## 配置与种子

| 项 | 值 |
|----|----|
| DUT | `libext.fifo.StreamLifo`，dataType=UInt(16 bits)；主配置 (depth=8, N=2)，T-D4 追加 (8,4) |
| seed | `doSim(name, seed)`：T_D0=1、T_D1=2、T_D2=3、T_D4=5（同 doSim 内 N=4 段亦 5）、T_R1_s1=1；T-R1 另 `stim.setRandState(RandState(1))` |
| TB 子模块 | `third_party/SpinalHDL-TB` @ `0b135ce`（分支 dev） |
| 版本栈 | Scala 2.13.16 / SpinalHDL 1.15.0 / sbt 1.5.8 / scalatest 3.2.19 / Verilator 5.030 |
| 平台代码状态 | 含首轮修复（T-D4 断言常量与在途激励、`xFire` ignoreFilters 双声明）后的**第 2 轮**结果；首轮失败见「异常与修复」 |

## 执行命令（逐字可复制）

```bash
SBT_JAR="$HOME/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools
./run_lifo_tests.sh smoke
# 等价单例（逐例独立进程，§16 FST 隔离）：
java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot \
  "testOnly libext.fifo.StreamLifoTest -- -z \"T-D0 smoke 基本LIFO\""
```

## 结果

| 用例 | 结果 | 关键指标（真实日志） |
|------|------|---------------------|
| T-D0 smoke 基本LIFO | **PASS** | pushFire=3 cmdFire=3 rsp=3 残余=0 cycles=18；值/延迟/顺序 C,B,A 由逐拍 checker 断言，零失配 |
| T-D1 满空边界当拍反压 | **PASS** | pushFire=8 cmdFire=8 rsp=8 cycles=38；满拍 4 次 drive valid 零 fire、空拍 6 次零 fire、排空后无虚假 rsp |
| T-D2 occ1同拍槽复用旧值弹出 | **PASS** | pushFire=3 cmdFire=3 rsp=3；同拍双 fire 成立、occ 净 0、`reuseCnt>=1` |
| T-D4 在途窗口定向S2S3S4 | **PASS**（第 2 轮） | (8,2)：9/9/9，inflight bins `0=6 1=2 2=1`；(8,4)：inflight bins `0=6 3=1 4=1` → `[2,N-1]` 与 `N` bin 实证 |
| T-R1 约束随机soak seed=1 | **PASS**（第 2 轮） | ops=5000、cycles=6040、pushFire=2504、cmdFire=2497、`CV-lat=2497/2497`、`CV-reuse=1664`；`coverage=100.0% goalReached=true` |

断言违例数：checker 逐拍不变式（occupancy 账本 / 当拍 ready / illegal fire / rsp 精确 N 拍 / 保序）在 5 例中**全部零违例**。

## 覆盖率摘要

| CoverGroup | goal | 结果 |
|-------------|------|------|
| `StreamLifoCg(8,2)` @ T-R1 s1 | 100 | **100.0%，goalReached=true**；cp_occ 5/5、cp_occCls 3/3、cp_push 2/2、cp_cmd 2/2、cp_inflight 3/3、cp_reuse 1/1、cp_rsp 1/1；cross `fire_x_occCls` **12 bins = 8 covered + 4 ignored**（4 组合结构不可达，计划 §5 评审口径） |
| 定向例（不判 goal） | 62.7% (T-D0) / 74.0% (T-D1) / 81.0% (T-D2) / 84.6% (T-D4 的 (8,4) 段) | 定向 case 只承担精确触发，覆盖率达标由 T-R1 负责——计划 §4 划分依据 |

覆盖率 report 全文落在各 case 日志内（`cg.report` 在 finish 打印）；无独立覆盖率文件（vsc 报告为文本，随日志归档）。

## 证据索引

| 类型 | 路径 |
|------|------|
| 逐例 runner 日志 | `simWorkspace/logs/runner_T-D0_smoke_基本LIFO.log` 等 5 份 |
| 平台内部日志 | `simWorkspace/logs/StreamLifo_<case>.log`（逐行 flush，含 cg.report） |
| 波形 FST | `simWorkspace/StreamLifoSimEnv/<doSimName>/wave.fst`；**留存策略：同 toplevel 工作区复用，仅保留该 toplevel 最近一次运行**（T_D0 原始 FST 已被后续用例覆盖） |
| 生成 RTL | `simWorkspace/StreamLifoSimEnv/rtl/StreamLifoSimEnv.v` |
| 修复归档 | `doc/debug_archive/20261211_StreamLifo_smoke-td4-assert-and-tr1-cross-denominator.md` |

## 追溯回填

本次运行回填 `doc/verif_plan/StreamLifo.md` §6 以下行 pending→pass：
S-R1a、S-R1b、S-R2a、S-R2b、S-R2c、S-R3a、S-R3b、S-R3c、S-R4a、S-R6a、S-R6b、S-R7b（T-R1 部分）、R5。

## 异常与修复

见 `doc/debug_archive/20261211_StreamLifo_smoke-td4-assert-and-tr1-cross-denominator.md`（3 项，全 DV 侧）：
T-D4 断言常量笔误、T-D4 在途 bin 激励不足、vsc `illegalFilters` 不排 cross 分母的库语义误假设（改 ignore+illegal 双声明）。

## 结论与后续

- **支持结论**：平台（SimEnv 逐拍 checker + vsc 约束随机/覆盖率挂接）可用；P0 核心功能、协议契约、同拍槽复用、在途窗口语义、覆盖率模型达标性均获实证；`§14` 时序语义在 1.15.0 + Verilator 下按已核实行为成立（A-DV8 复核得运行印证）。
- **不宣称**：本轮为 smoke，不含 P1 判定表全覆盖（T-D3）、性能稳态（T-D5）、复位（T-D6）、角配置（T-C1）、负测试（T-N1）——这些属 nightly，另份归档。
- 波形交叉验证：T-D0 原始 FST 被覆盖，改为 smoke 后单独重跑边界用例取波形，见 nightly 归档「证据索引」。
