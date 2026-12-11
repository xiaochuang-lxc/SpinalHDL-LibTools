# 运行归档：仓库升级至 vsc 可用栈（验收冒烟）

## 运行标识
- 日期：2026-12-11
- 运行名：repo-vsc-stack-upgrade-smoke
- 目的与级别：仓库版本栈升级验收（用户指令「对本仓库进行升级，保障能够使用 vsc」）；非 DUT 用例，属平台/环境级冒烟

## 配置与种子
- 升级前：Scala 2.11.12 / SpinalHDL 1.11.0 / scalatest 3.0.8（不满足 SpinalHDL-TB §T1 对齐要求）
- 升级后：**Scala 2.13.16 / SpinalHDL 1.15.0 / scalatest 3.2.19 / sbt 1.5.8（原已符合）**
- TB 引用：`git submodule add -b dev https://github.com/xiaochuang-lxc/SpinalHDL-TB.git third_party/SpinalHDL-TB`，钉住 commit **0b135cef6ede68d9f0df19242cc190df25641d4**（GitHub 可达性已实证，ls-remote dev 头一致）；build.sbt 相对路径 `RootProject(file("third_party/SpinalHDL-TB"))` + `dependsOn`，z3-turnkey 4.14.1 经传递依赖引入
- vsc 冒烟 seed：RandState(42L)（复现性比较用双 fresh 对象同种子）
- 平台代码状态：升级改动后首跑

## 升级改动清单
| 文件 | 改动 | 原因 |
|------|------|------|
| `build.sbt` | 版本栈三行 + TB RootProject dependsOn + idsl-plugin_2.13 | §T1 标准配方；compilerPlugin 不跨工程传递须自声明（§T8） |
| `src/test/scala/libext/{bitmap/BitMapTest,bitmap/IcarusBackendSpikeTest,bus/dataBus/DataBusShiftTest,streamExt/ByteWrrTest}.scala` | `org.scalatest.FunSuite` → `funsuite.AnyFunSuite` | scalatest 3.2 移除旧基类 |
| `src/main/scala/libext/bitmap/BitMap.scala`(×4)、`cache/RdataRefill.scala`(×2)、`streamExt/StreamFragmentFifoWithDrop.scala`(×1)、`memext/MemWriteFirst.scala`(×1) | 中缀无参调用 `x setAsReg ()`/`x simPublic()` → 点号 `x.setAsReg()` | Scala 2.13 禁止中缀传 `()` |
| `src/main/scala/libext/cache/RdataRefill.scala:16` | `out Bool().setAsReg()` → `out(Bool()).setAsReg()` | 2.13 下该链式形态命中 `IODirection.apply(datas: T*): Unit` 重载（1.15.0 IODirection.scala:84，sources.jar 核实）；裸 `out Bool()` 形态仍合法（探针实证） |
| `src/test/scala/libext/tools/VscStackSmokeTest.scala` | 新增（验收用例） | vsc 端到端冒烟 |

## 执行命令（逐字可复制）
```bash
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools
SBT_JAR="/Users/feng/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
# 1) 全量编译
java -Xms512m -Xmx3g -classpath "$SBT_JAR" xsbt.boot.Boot "compile; Test/compile"
# 2) vsc 栈冒烟
java -Xms512m -Xmx3g -classpath "$SBT_JAR" xsbt.boot.Boot "testOnly libext.tools.VscStackSmokeTest"
# 3) SpinalSim 运行时回归探针（1.15.0 + Verilator）
java -Xms512m -Xmx3g -classpath "$SBT_JAR" xsbt.boot.Boot "testOnly libext.bus.dataBus.DataBusShiftTest -- -z \"包长递增，每拍移出固定字节长度\""
```

## 结果
| 项 | 结果 | 关键指标 |
|----|------|----------|
| `compile; Test/compile` | **pass** | main 30 文件 + test 8 文件 + TB 子模块全绿（历经 3 轮编译器反馈修复） |
| VscStackSmokeTest | **pass** | 400 次 Z3 求解全 UNSAT=false；约束兑现（alignEn=1 ⇒ v&3==0）；CoverGroup **type coverage 100.0%，goalReached=true**；ignoreFilters 生效（(0,0,1) ignored）；同 RandState 双对象首笔值一致 |
| DataBusShiftTest 单例 | **pass** | SpinalSim(Verilator) 在 1.15.0 下编译、仿真、断言链路全通 |
| 首轮冒烟两次失败（如实记录） | 已定位非库缺陷 | ① zero bin 0 命中：dist `:=` 按每值计致 mid 权重 4800/4994，测试权重推导错，改 `:/` 区间均分；② 复现性断言错：拿已前进 401 步的流与新种子对象比，改双 fresh 对象同 RandState |

## 覆盖率摘要
仅冒烟用自建 CoverGroup（SmokeCg）：type coverage 100.0%，goal 100 达标；report 全文见 `/tmp/vsc_smoke3.log`。非 DUT 覆盖率，无归档留存必要，冒烟文件保留于 test 侧作环境自检。

## 证据索引
- 编译日志：/tmp/upgrade_compile1.log（2.11→2.13 首轮 8 错）、/tmp/upgrade_compile2.log（out 重载暴露）、/tmp/upgrade_compile3.log（SimEnv 接口反馈）、/tmp/upgrade_compile4.log（全绿）
- 冒烟日志：/tmp/vsc_smoke.log（首轮 82.1%）、/tmp/vsc_smoke2.log（100% 但复现断言错）、/tmp/vsc_smoke3.log（pass）
- 运行时探针日志：/tmp/databus_shift_1_15.log
- 1.15.0 源码核实：`/tmp/spinalhdl-src-vXBAju/core/spinal/core/IODirection.scala:69/75/84`（out 重载）、`Data.scala:369`（setAsReg）
- 子模块：`.gitmodules`、`third_party/SpinalHDL-TB`（gitlink @0b135ce）

## 追溯回填
本运行不属于 StreamLifo 计划追溯矩阵行；对应回填 `doc/verif_plan/StreamLifo.md` 的 §1 环境与 §5 覆盖率模型前提（Scala 2.13 栈 vsc 可用），已同步修订该计划文档。

## 异常与修复
无 DUT 缺陷。环境/测试侧修复见「结果」表首轮两项；均非 doc/debug_archive/ 门禁场景（新建/升级开发，非仿真失败修复改动）。

## 结论与后续
- **支持结论**：本仓库现已具备 vsc（约束随机 + 功能覆盖率）完整能力，StreamLifo DV 及后续验证可基于 TB 栈展开；T-R1 类随机 case 可迁移 vsc RandObj，覆盖率可迁移 CoverGroup（§T7.4 装配序：init → addCallback → start）。
- **不宣称**：TB 各 agent（StreamSource/Sink 等）在真实 DUT 上的运行时时序行为未证（§T9 待核实）；SKILL §14 时序语义核实版本为 1.11.0，跨版本沿用于 1.15.0 前需按「依赖源码核实流程」复核（VscSim.scala 注释佐证非实证）。
- 后续：StreamLifo 仿真编码在新栈上继续（SimEnv 已按新接口编译通过）；子模块 gitlink 与 .gitmodules 已 staged，提交由用户决定。