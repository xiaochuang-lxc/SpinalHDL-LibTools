# StreamLifo 运行归档 — nightly 定向集 + T-R1 多 seed

## 运行标识

| 字段 | 内容 |
|------|------|
| 日期 | 2026-12-11 |
| 运行名 | StreamLifo nightly（含第 1 轮全量 + 第 2 轮 6 例修复重跑 + 补跑 T-O1） |
| 级别 | nightly（P0+P1 定向 + 随机固定 seed 集 + 角配置 + 负测试） |
| 目的 | 覆盖计划 §7 nightly 分级全部条目：TP-4.2/4.3 判定表、TP-5.1/5.2 性能稳态、TP-6.3 复位、TP-7.1 非法配置、TP-7.2 角配置、TP-8.1 X 态观测、TP-8.2 生成产物形态、T-R1 seeds 2-8 |
| 用例集 | 第 1 轮 16 例：T-D3、T-D5、T-D6、T-D7、T-C1×4、T-N1、T-R1 s2-8；第 2 轮 7 例：失败 6 例重跑 + T-O1 |

## 配置与种子

| 项 | 值 |
|----|----|
| DUT 配置 | 主 (8,2)；T-D5/T-C1 d16n2 用 (16,2)；T-C1 另用 (8,3)/(8,4)/(2,2)；T-D4 N=4 段 (8,4) |
| seed | `doSim` seed：T_D3=4、T_D5=6、T_D6=7、T_D7=8、T_C1_d2n2=9、T_C1_d8n3=10、T_C1_d8n4=11、T_C1_d16n2=12、T_O1=13；T-R1 s2..s8 用 `seed=N` 且 `stim.setRandState(RandState(N))` |
| TB 子模块 | `third_party/SpinalHDL-TB` @ `0b135ce`（dev） |
| 平台代码状态 | 第 1 轮 = smoke 修复后；第 2 轮 = nightly 修复后（`StreamLifoTest.scala` T-D3/cornerSkeleton 计数、`StreamLifoSimEnv.scala` 守恒基线） |
| 后端 | 第 1/2 轮 Verilator + FST；T-O1 单独 `withIVerilog + withWave`（VCD） |

## 执行命令（逐字可复制）

```bash
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools
./run_lifo_tests.sh nightly
./run_lifo_tests.sh rerun "T-D3 中间水位同拍与边界判定表" "T-D6 中途复位废弃在途" \
  "T-C1 角配置 depth2 N2" "T-C1 角配置 depth8 N3" "T-C1 角配置 depth8 N4" \
  "T-C1 角配置 depth16 N2" "T-O1 X态观测iverilog"
# 波形交叉验证（取波形须在最后一次同 toplevel doSim 后立即执行）
./run_lifo_tests.sh one "T-D1 满空边界当拍反压"
wawk doc/debug_archive/wawk/20261211_StreamLifo_td1_boundary.wawk \
  simWorkspace/StreamLifoSimEnv/T_D1/wave.fst
```

## 结果

### 第 1 轮（16 例）：10 PASS / 6 ERROR

| 用例 | 结果 | 关键指标 / 现象 |
|------|------|----------------|
| T-D3 中间水位同拍与边界判定表 | 第1轮 **ERROR** → 第2轮 **PASS** | 超时（watchdog 100000 周期）→ pushFire=12 cmdFire=12 rsp=12 残余=0 cycles=30，CV 95.83% |
| T-D5 稳态吞吐零气泡 | **PASS** | pushFire=78 cmdFire=78 rsp=78 cycles=110；rsp 图案 `00111111`、64 拍双 fire 率 1.0、i≥2 每拍 rsp.valid、occ 恒 8 |
| T-D6 中途复位废弃在途 | 第1轮 **ERROR** → 第2轮 **PASS** | `守恒违例 push=5 rsp=1 残余=0` → 修复后 pushFire=5 cmdFire=2 rsp=1 残余=0（Δ 守恒），`rstInflightCnt>=1` |
| T-D7 生成产物readFirst形态 | **PASS** | 静态核对：mem 读在写前且同 always 块（见日志 `readFirst 形态核对通过`） |
| T-C1 角配置 depth2 N2 | 第1轮 **ERROR** → 第2轮 **PASS** | 6/6/6，CV 80.21% |
| T-C1 角配置 depth8 N3 | 第1轮 **ERROR** → 第2轮 **PASS** | 13/13/13，CV 78.13% |
| T-C1 角配置 depth8 N4 | 第1轮 **ERROR** → 第2轮 **PASS** | 13/13/13，CV 81.25% |
| T-C1 角配置 depth16 N2 | 第1轮 **ERROR** → 第2轮 **PASS** | 21/21/21，CV 80.21% |
| T-N1 非法参数elaboration拒绝 | **PASS** | 4 组非法配置全部拒绝，实测消息：`(8,1)→"readLatency must be >= 2 (block RAM region)"`、`(1,2)/(3,2)/(6,2)→"depth must be power of 2"`（异常类型 `IllegalArgumentException`） |
| T-R1 seed=2..8 | **7 例全 PASS** | 见下表 |
| T-O1 X态观测iverilog（补跑，仅观测） | **PASS**（观测项） | Icarus 后端可用；复位后未 push 时 `rsp.valid=false`、payload 原始读值 `0x90a1`（X 经 Icarus 随机化，§14.6 一致，不判据） |

### T-R1 多 seed 覆盖率（nightly 主体证据）

| seed | cycles | pushFire | cmdFire | vsc coverage | goalReached |
|------|--------|----------|---------|--------------|-------------|
| 2 | 6681 | 2502 | 2498 | 100.0% | true |
| 3 | 6540 | 2503 | 2498 | 100.0% | true |
| 4 | 6998 | 2500 | 2500 | 100.0% | true |
| 5 | 6339 | 2504 | 2497 | 100.0% | true |
| 6 | 4903 | 2504 | 2497 | 100.0% | true |
| 7 | 5635 | 2500 | 2500 | 100.0% | true |
| 8 | 4018 | 2504 | 2497 | 100.0% | true |

（smoke 的 seed=1：cycles=6040、2504/2497、100.0% true → **8/8 seed 全达标**）

seed=1 分项（`cg.report` 全文在日志）：cp_occ 5 bins 全命中（0=1136/1=689/mid=2812/d-1=819/full=590）、cp_inflight 3 bins（0=449/1=690/2=1365）、cp_reuse=1664、cp_rsp=2497、cross 12 bins = 8 covered + 4 ignored。

## 覆盖率摘要

- **goal 判据仅施加于 T-R1**（计划 §4/§5 设计）：8/8 seed `coverage=100.0% / goalReached=true`，核心 cross 合法 8 组合 100%，illegal 零命中（`illegalFilters` 与 checker 断言双保险均未触发异常）。
- 定向/角配置例覆盖率 65%~96%，**不作为达标判据**，仅记录；无「pass 但指标异常」需分析项。
- 角配置各 (depth,N) 使用独立 `StreamLifoCg(depth,N)` 实例（bins 随参数条件构造），逐例独立进程隔离 `CovergroupRegistry`。

## 证据索引

| 类型 | 路径 |
|------|------|
| 第 1 轮 runner 日志 | `simWorkspace/logs/runner_T-D3_*.log`、`runner_T-D5_*.log` … `runner_T-R1_约束随机soak_seed=8.log`（16 份） |
| 第 2 轮重跑日志 | 同名文件被覆盖为最新 PASS 结果；第 1 轮失败关键行已摘录进修复归档 |
| 平台内部日志 | `simWorkspace/logs/StreamLifo_<case>.log`（含 `cg.report` 全文） |
| 波形 FST | 取证当时只引了易失路径 `simWorkspace/StreamLifoSimEnv/T_D1|T_D6/wave.fst`（同 toplevel 仅留最近一次，已被后续轮次覆盖删除）。**2026-12-11 19:35 补做可复核副本**：`doc/debug_archive/wave/20261211_StreamLifo_t_d1.fst`、`..._t_d6.fst`（同一 wawk 程序重跑，输出逐值一致），另含缺陷复现 `..._t_diag1.fst`、`..._t_diag2.fst` |
| wawk 程序 | `doc/debug_archive/wawk/20261211_StreamLifo_td1_boundary.wawk`、`doc/debug_archive/wawk/20261211_StreamLifo_td6_reset_partition.wawk`（本次新增：`..._tdiag1_counting.wawk`、`..._tdiag2_filllag.wawk`） |
| 修复归档 | `doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md` |

## 追溯回填

本次运行回填 `doc/verif_plan/StreamLifo.md` §6 余下行 pending→pass：S-R4b、S-R5a、S-R5b、S-R7a、S-R7b、设计 §2.3 边界双 valid、设计 §5 在途复位废弃、设计 §8 !valid payload 未定义（观测项）、设计 §7 A1 readFirst、S-R7a 消息文本（假设表相关条目同步闭环）。

## 异常与修复

第 1 轮 6 例 ERROR 全为 DV 侧（无 DE 改动、无 DE 提案）：详见
`doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md`
（含边界反压契约与复位废弃在途两项波形实证）。

## 结论与后续

- **支持结论**：nightly 分级通过——P0/P1 定向 22 个 test（含 T-D4 两段、8 seed 随机、4 角配置、负测试、观测项）全 PASS；checker 逐拍不变式在全部运行中零违例；vsc 覆盖率模型 8/8 seed 达标且跨 seed 稳定（bug 发现率曲线：第 1 轮暴露的 3 类问题均为平台记账缺陷，第 2 轮起无新 DUT 侧问题）。
- **不宣称签核**：签核回归要求「P0-P2 全量 + 多 seed + 角配置全扫 + 连续 N 轮无新 bug」——本轮仅 1 轮重跑全绿，未做第二轮独立复跑确认收敛，亦未跑 `depth`/`N` 全参数扫描与 T-C1 之外的随机角组合。签核前置条件见计划 §7。
- 后续建议：① 连跑 2 轮 nightly 确认 bug 发现率收敛；② 若需签核，扩 T-R1 至 16 seed 并对 (2,2)/(16,2) 各跑 1 seed 随机（当前角配置仅定向）；③ T-O1 的 X 态观测结论回填规范文档（spec 未定义 !valid payload 值，属观测项）。

> 补充（同日稍后）：本归档之后已执行全量独立复跑 3 轮（各 22/22 PASS，含 T-O1），见 `doc/run_archive/20261211_StreamLifo_full.md`（主体为 R2，R3/R4 记录于「追加收敛轮次」）；上述建议 ① 已闭环（判据 4 轮次 3/3 达标）；建议 ③ 已回填 `doc/design/StreamLifo.md` §8（T-O1 实证值 0x90a1）；建议 ②（seeds 扩至 16、角配置随机 soak）仍是签核缺口。
