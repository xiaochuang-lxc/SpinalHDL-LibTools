# StreamLifo 仿真平台搭建文档

> §P10 REQUIRED 字段全列。首跑前落盘（2026-12-11）。平台迭代须同步更新本文档。

## DUT 与规范

| 项 | 值 |
|----|----|
| DUT | `libext.fifo.StreamLifo`（read-on-pop 命令/响应式 RAM LIFO） |
| 参数配置 | (depth,N) ∈ {(8,2) 主配置, (8,3), (8,4), (16,2), (2,2) 角}；dataType=UInt(16 bits)（DV 选取） |
| 规范来源 | `openspec/changes/ram-lifo/specs/ram-lifo/spec.md`（R1-R7/S-Rxy）+ `doc/design/StreamLifo.md`（2026-12-11 定稿） |
| 验证计划 | `doc/verif_plan/StreamLifo.md`（2026-12-11 vsc 重规划版） |
| 黑盒纪律 | **未读 DUT Scala 源码**（用户指令）；接口契约来自设计文档 + 编译器反馈（A-DV1/2/5 闭环路径见计划 §0） |

## 目录结构（main/test 镜像）

| 文件 | 职责 |
|------|------|
| `src/main/scala/libext/fifo/StreamLifo.scala` | DUT（DV 不读） |
| `src/test/scala/libext/fifo/StreamLifoSimEnv.scala` | 环境：继承 DUT；init/驱动 helper（driveCycle 拍级精确 + 返回本沿 fire 实况、pushOne/cmdOne 阻塞式）/逐拍 checker（沿前快照、occupancy 账本、当拍 ready 语义、rsp 精确 N 拍、线性化先 cmd 后 push）/参考模型（refStack+pending）/randomSoak/日志/终检 |
| `src/test/scala/libext/fifo/StreamLifoRandom.scala` | vsc 三件套：`StreamLifoStim`（RandObj 逐拍激励，五档 dist 约束块 + enabled 开关）、`LifoCycleTx`（逐拍采样事务）、`StreamLifoCg`（CoverGroup，bins 随 depth/N 条件构造，x_fire illegalFilters） |
| `src/test/scala/libext/fifo/StreamLifoTest.scala` | 测试套件（AnyFunSuite）：T-D0~T-D7 定向、T-R1 seeds1-8、T-C1 四角、T-N1 负测试、T-O1 iverilog 观测 |

## 构建配置

- 版本栈：Scala 2.13.16 / SpinalHDL 1.15.0 / sbt 1.5.8 / scalatest 3.2.19（AnyFunSuite）
- SpinalHDL-TB：**git submodule** `third_party/SpinalHDL-TB`，URL `https://github.com/xiaochuang-lxc/SpinalHDL-TB.git`，分支 dev @ `0b135ce`；build.sbt 相对路径 `RootProject(file("third_party/SpinalHDL-TB"))` + `dependsOn`（§T1 标准配方）
- 关键设置：`Test / fork := true`、`-Xmx2g`、`parallelExecution := false`、`testGrouping` 每 suite 独立 SubProcess
- SimConfig 三件套：`SpinalConfig(nameWhenByFile=false, genLineComments=true, mergeSyncProcess=false)` + `.withFstWave`

## agent 清单

| agent | 协议 | 策略 |
|-------|------|------|
| push 驱动 | Stream(push) | 定向：pushOne 阻塞（waitSamplingWhere(ready) 返回即 fire 沿→立即拉低，§14.5 尾拍规则）；随机：driveCycle 逐拍写 valid/payload，占空比由 stim 约束 |
| popCmd 驱动 | Event(popCmd) | 同上 cmdOne/driveCycle |
| popRsp 监视 | Flow(popRsp) | 无独立监视线程——**并入逐拍 checker**（onSamplings 沿前快照，仅 valid 拍读 payload，A-DV7）；Flow 下游恒收无反压 |
| 队列上限 | — | 无弹性队列：pending 深度受 DUT cmd.ready(occ>0) 与线性化模型天然约束，rsp 逐拍精确断言不需缓冲 |

## checker 策略

- **逐拍不变式**（onSamplings，全 case 常开）：`occ == refStack.size` 账本（TP-6.2）；`push.ready==(occ<depth)`、`cmd.ready==(occ>0)` 当拍语义（TP-1.2/2.2）；illegal fire 断言（双保险之一）；rsp 到期队列头 `cycle==due` + 值全等（TP-2.3）；无在途 cmd 时 rsp.valid=0（TP-2.2）
- **线性化模型**：cmd fire 拍弹旧顶入 pending(值, cycle+N)；**同拍双 fire 先 cmd 后 push**（S1 槽复用语义，设计 §2.3）
- **事务归属**：不用 SpinalHDL-TB Scoreboard（黑盒自实现有序 pending 队列，规避 §T8 reorder 陷阱）
- **复位对账**：doReset 显式 resetModel() 清零 + 复位期 onSamplings 被 isSamplingEnable 门控天然挂起（A-DV6/8）；同沿 driver/checker 唤醒序无保证 → **跨线程读模型/ready 前先空转一拍沉淀**（randomSoak 的 ops 计数用「本沿 driveCycle 返回值」即沿前快照，线程内自洽）
- **终检**（finish）：排空 N+4 拍、pending 空、多重集守恒 `pushFire == rsp + 残余`、`cmdFire == rsp` 一一对应

## 覆盖率模型

- CoverGroup：`StreamLifoCg(depth, N)`（计划 §5 声明契约的实现体），项：cp_occ（depth=2 退化 [0,1,2] 条件构造）/ cp_occCls×cp_push×cp_cmd cross 12 组合（**4 组合结构不可达 → `ignoreFilters` 排分母 + `illegalFilters` 拦截 双声明**，与 checker 断言三重保险；合法 8 组合 goal 100%）/ cp_inflight（iff=pushFire，N=2 退化）/ cp_reuse（iff=双 fire，atLeast=1）/ cp_rsp（iff=rspValid；延迟精确度=checker 断言即覆盖）
- 采样点：checker 回调尾部、全部断言之后（装配序 init→installChecker→sample 内嵌，§T7.4）
- 非 covergroup：CV-wrap、CV-rst-inflight 为累计量/复位域事件 → Scala 计数器 + finish/T-D6 断言（计划 §5 理由成文）
- goal=100；T-R1 每 seed 断言 `cg.goalReached`（红线：不降 goal/乱加 ignore）
- 报告：finish print `cg.report` + goalReached 进日志；逐例独立进程隔离 CovergroupRegistry

## 运行方法（逐字可复制）

```bash
# 启动器（IDEA 用户级插件，勿加 -batch）
SBT_JAR="$HOME/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools
# 编译
java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot "Test/compile"
# 单例（完整用例名防 -z 子串误匹配；每例新进程 = FST 隔离）
java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot \
  "testOnly libext.fifo.StreamLifoTest -- -z \"T-D0 smoke 基本LIFO\""
# 全量（testGrouping 已按 suite 分进程；suite 内多用例仍受 FST 第 3 次崩溃约束 → 回归一律逐例 -z 循环，见 run_bitmap_tests.sh 同型脚本）
```

- 波形：FST 落 `simWorkspace/<编译类名=StreamLifoSimEnv>/<doSimName>/wave.fst`（**仅留最近一次**，见限制 6）；生成 RTL 落 `simWorkspace/StreamLifoSimEnv/rtl/`（按编译类名，非 doSim 名）；日志双输出 `simWorkspace/logs/StreamLifo_<case>.log` 逐行 flush，断言先落盘再抛出
- 逐例隔离回归脚本：`./run_lifo_tests.sh [smoke|nightly|full|<任意模式名> <完整用例名...>]`，日志 `simWorkspace/logs/runner_<用例名>.log`（**下一轮同名覆盖**；需要多轮收敛证据时把控制台汇总复制入 `doc/run_archive/logs/<日期>_<模块>_<轮次>.log`，指标本身逐值写入运行归档表格）
- 超时兜底：`init(name, timeoutCycles)` fork waitSampling(n)+simFailure（周期计，非 SimTimeout 时间单位）；T-R1 用 60000 拍

## 已知限制（2026-12-11 运行后回填修订）

1. ~~io 成员名首拍读数待实证~~ **已闭环**：T-D0 首拍 `occupancy` 与账本一致（A-DV2 关闭）。DUT 内部白盒线网（`push_fire`/`popCmd_fire`/`stack_pointer`/`raddr`/`mem<i>`）**无需 simPublic 即出现在 FST**，波形交叉验证可直接引用（但 Scala 侧仍不得读 DUT 源码，黑盒纪律不变）
2. §14 语义已按 1.15.0 源码复核并得运行印证（全部 case checker 零失配）。**波形交叉验证已做**，见 `doc/debug_archive/wawk/`（注意本机 wawk 为 **Python 方言**，与 spinal-wawk-debug 示例的 Rust WAL 语法不同：`wawk program.wawk trace` 无 `-f`；语句必须 `;` 结尾；**变量一律声明在 `BEGIN: { var … }`，顶层与 whenever 规则块内的 `var` 都失败**（后者报 `variable x is undefined`，已实测），规则块内只能用普通赋值；**不支持 `@cluster`**；DUT 内部信号需全路径 `TOP.<toplevel>.<signal>`，`TOP.*` 仅含 simPublic/顶层别名字段；`printf` 格式串内非 ASCII 会输出乱码（实测中文单位字被输出为单个 `æ`），输出标签一律用 ASCII）
3. T-O1 依赖 iverilog（§14.6：X 态读返回随机值，仅观测不判据）——实测 valid=0 拍 payload=`0x90a1`，符合预期；T-N1 异常为 `IllegalArgumentException`，消息实测为 `readLatency must be >= 2 (block RAM region)` / `depth must be power of 2`（弱断言只校类型+关键词，消息文本不作判据）
4. T-D7 为生成产物静态核对（mem 读在写前、同 always 块近似判据：读→写区间无新 always），人工复核留证据在日志
5. 同 JVM 连跑多 doSim FST 第 3 次起 SIGSEGV（Verilator 5.030）——回归必须逐例进程；`testGrouping` 只隔离到 suite 级
6. **波形仅留最近一次**：同一 toplevel 的 `simWorkspace/StreamLifoSimEnv/` 会在每次编译时清空旧 doSim 目录（实测仅剩最后一次 + `rtl/`）。**波形核对必须「单例跑完立即跑 wawk」**，不得指望事后取波形；**作为修复归档证据的 FST 必须当场 `cp` 入 `doc/debug_archive/wave/`**（只写工作区路径 = 事后不可复核，已实际踩过）。**归档证据需两层 wawk**：统计型（定位量级）+ 逐拍快照型 `*_cycle.wawk`（转录 WaveDrom 用，skill 模板必填项，踩过一次漏执行）；**图内嵌在所属证据小节内**（不单独成节），每图上方带 `wavedrom-verify` 注解，转录值用 spinal-wawk-debug skill 固化脚本 `scripts/verify_wavedrom.py` 与真实输出逐值比对（手抄 7 张图出现过 1 处错：`1....` 应为 `10...`；项目内不再留一次性校验脚本）
7. **checker 不得读 `occupancy` 做激励反馈**：沿前快照滞后≥1 拍（§14），在 `while` 填充循环里会造成多写 1 笔死等——平台纪律：**填满/排空一律用固定笔数**，`waitOcc` 仅用于对齐断言时刻（见修复归档缺陷 2）
8. **finish 守恒按「自上次复位以来」增量核算**（`pushBase/cmdBase/rspBase` 在 `resetModel()` 快照）：复位合法废弃在途 cmd，其 push fire 留在旧账本（波形实证见修复归档证据 2）
9. **同拍双 fire 的栈内存量不变**：定向 case 的跟踪变量语义必须是**栈内存量**而非 push 累计（否则高估致 `waitOcc` 挂死），见修复归档缺陷 1
10. vsc `cross` 的 **`illegalFilters` 仅命中抛异常、不排除分母**（CrossModel.scala:92-121 源码核实）——结构不可达组合需 `ignoreFilters + illegalFilters` 双声明
11. **证据生成专用套件与回归套件分离**：`src/test/scala/libext/fifo/StreamLifoDiagTest.scala`（T-DIAG1/2）把已修好的 buggy 写法原样复现（仅死等→有界轮询）以产生可复核波形，**不计入 smoke/nightly/full 的 22 例收敛轮次**；新增回归用例请写进 `StreamLifoTest.scala`，证据复现写进 Diag 套件，两者命令均逐例隔离进程
