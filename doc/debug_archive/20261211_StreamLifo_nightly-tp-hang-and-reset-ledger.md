# StreamLifo nightly 首轮 6 例失败修复归档

| 字段 | 内容 |
|------|------|
| 日期 | 2026-12-11 |
| 模块 | `libext.fifo.StreamLifo`（DV 侧 test 平台） |
| 失败现象 | nightly 首轮 16 例中 6 例 ERROR：T-D3、T-D6、T-C1×4。T-D3/T-C1 为 watchdog 100000 周期超时（日志末行 `[WATCHDOG]`，复位检查后无任何进度行）；T-D6 为 `AssertionError: finish: 多重集守恒违例 push=5 rsp=1 残余=0` |
| 运行归档 | `doc/run_archive/20261211_StreamLifo_nightly.md`（第 1 轮失败、第 2 轮重跑） |
| 改动类型 | **DV（test 侧）全部**；无 DE 改动 |
| 证据索引 | wawk 程序 8 份 `doc/debug_archive/wawk/`：统计型 4 份（td1_boundary / td6_reset_partition / tdiag1_counting / tdiag2_filllag）+ 逐拍快照型 4 份（td1_cycle / td6_cycle / tdiag1_cycle / tdiag2_cycle，WaveDrom 转录源）；FST 副本 4 份 `doc/debug_archive/wave/`；WaveDrom 图 7 张（**内嵌于各证据小节**，每图上方带 `wavedrom-verify` 机器可读注解）；转录校验用 spinal-wawk-debug skill 固化脚本 `scripts/verify_wavedrom.py`；证据 4/5 由 `src/test/scala/libext/fifo/StreamLifoDiagTest.scala` 生成（非回归用例） |
| DE 用户决策结果 | **N/A**——根因归属全部排除 main RTL（见下），无 DE 提案需裁决 |

## 问题定位次序（先归属后排查，SKILL 硬规则）

可疑代码归属：checker 账本与激励序列均在**自研 test 侧**（`src/test/scala/libext/fifo/`）；DUT 为自研 main（非官方 lib）。判定 DUT 是否违约的直接手段是波形核对自研送入值/输出是否符合协议契约，故先做边界契约波形实证，再定性 test 侧记账缺陷。

## 波形证据

> **取得时点与可复核性声明（诚实标注）**
> 1. 证据 1、证据 2 是在**改动前**取得的（遵守门禁规则 1）；证据 4、证据 5 是 **2026-12-11 17:0x–19:3x 事后补做**——缺陷 1/2 在首版归档时只用了「日志 + 排除法」（原证据 3），**不构成门禁要求的直接波形实证**，属于本次归档的合规缺口，现补实。
> 2. 首版引用的 `simWorkspace/StreamLifoSimEnv/T_D1|T_D6/wave.fst` 已被后续回归轮次覆盖删除（SpinalSim 同 toplevel 工作区每次编译重置，见平台文档限制 6）——**只写路径不留副本 = 证据不可复核**。现 4 份 FST 已全部复制入 `doc/debug_archive/wave/`，并用**同一 wawk 程序**重跑复现，逐值与首版记录一致。
> 3. **WaveDrom 逐拍示意图（7 张，内嵌于各证据小节）同样是 2026-12-11 20:0x 补做**——首版归档完全缺失该图，而 `spinal-wawk-debug` 归档模板将其列为**必填项**，属执行漏洞。补做时发现：仅用统计型 wawk（计数器汇总）不足以满足“逐拍转录”，必须额外写 `*_cycle.wawk` 逐拍快照程序才能拿到每拍真实值。转录质量由 skill 固化脚本逐值校对（`python3 ~/.qoder-cn/skills/spinal-wawk-debug/scripts/verify_wavedrom.py <本文件>` → `VERDICT: ALL MATCH`，退出码 0；4 个篡改变异均被报 FAIL，退出码 1）；手抄过程中确实发现了 1 处错误（`push_fire` 写成 `1....`，而 `.` 是延续上一值）——**转录必须机器校对，不能靠目测**。首版补做时图曾集中写在独立「波形示意图」节，与证据分离不可对照阅读，已按用户要求重构为**每证据内嵌自己的图**；项目内一次性校验脚本已废弃，通用版固化进 skill。

本机 wawk 为 Python 方言（`/Users/feng/Desktop/Code/wal_eh`）：`wawk program.wawk trace`（无 `-f`），语句以 `;` 结尾，**变量一律声明在 `BEGIN: { var … }`、规则块内只能用普通赋值**，DUT 内部信号需全路径 `TOP.StreamLifoSimEnv.<name>`。

**图转录约定**：每张 WaveDrom 图内嵌在所属证据小节内，图上方紧邻一行 `<!-- wavedrom-verify: prog=… trace=… ts0=… n=… map=… -->` 注解（路径相对本文件目录）；每个 wave 字符 = 一行真实 printf 输出（`falling(clk)` 直读 = 本周期稳定值 = 下一上升沿采样值，ts 步进 10），无任何预期值填充。wave 串写法为**跳变显式、延续打点**：取值与上一拍相同写 `.`（电平/总线一律，总线 `=` 只在值变化时消耗一项 data），跳变处显式写新字符（如 `push_valid` 序列 1,0,1,1,1,1,0,0 → `"101...0."`）；首版 7 张图曾全部展开重复写值（32 条 wave），2026-12-11 由 skill 加固后用固化脚本 `--fix` 一键改写为打点并重跑确认（`COMPACT: 全部 wave 已打点` + `VERDICT: ALL MATCH`，退出码 0）。复核命令：`python3 ~/.qoder-cn/skills/spinal-wawk-debug/scripts/verify_wavedrom.py doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md`。

### 证据 1：满/空边界当拍反压契约成立（排除 DUT 侧）

| 项 | 内容 |
|-----|------|
| wawk 程序 | `doc/debug_archive/wawk/20261211_StreamLifo_td1_boundary.wawk` |
| 波形副本 | `doc/debug_archive/wave/20261211_StreamLifo_t_d1.fst`（1276 B，mtime 2026-12-11 19:35:10；源 `simWorkspace/StreamLifoSimEnv/T_D1/wave.fst`） |
| 重跑命令 | `java -Xms512m -Xmx2g -classpath <sbt-launch.jar> xsbt.boot.Boot "testOnly libext.fifo.StreamLifoTest -- -z \"T-D1 满空边界当拍反压\""` 后立即 `cp` FST；`wawk doc/debug_archive/wawk/20261211_StreamLifo_td1_boundary.wawk doc/debug_archive/wave/20261211_StreamLifo_t_d1.fst` |

真实输出（2026-12-11 19:35，与首版逐值相同）：

```
pushStall cycles:4 of which occ!=depth:0
cmdBlocked cycles:6 of which occ!=0:0
push_fire at full:0 cmd_fire at empty:0
```

→ `push.ready=0` 仅出现在 occ==depth、`cmd.ready=0` 仅出现在 occ==0，且无满拍 push_fire / 空拍 cmd_fire。DUT 严格满足 spec R1/R2「当拍」语义，**反压边界无违例**。

**逐拍波形图（转录源 `wawk/20261211_StreamLifo_td1_cycle.wawk`，ts=240..310）**——满态：`occ==depth` 连续 6 拍中 `push_valid` 高 4 拍，而 `push_fire` 恒 0：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_td1_cycle.wawk trace=wave/20261211_StreamLifo_t_d1.fst ts0=240 n=8 map=occupancy:occ,push_valid:push_v,push_ready:push_r,push_fire:push_f,cmd_valid:cmd_v,cmd_fire:cmd_f -->
```wavedrom
{signal: [
  {name: "clk",        wave: "p......."},
  {name: "occupancy",  wave: "==.....=", data: ["7", "8", "7"]},
  {name: "push_valid", wave: "101...0.", node: "..a....."},
  {name: "push_ready", wave: "10.....1"},
  {name: "push_fire",  wave: "10......", node: ".....b.."},
  {name: "cmd_valid",  wave: "0.....10"},
  {name: "cmd_fire",   wave: "0.....10"}
],
  edge: ["a->b ts=260..290 连续 4 拍 valid=1 / ready=0 / fire=0：满态当拍反压，无越界写入"]
}
```

**逐拍波形图（同程序，ts=370..420）**——空态：`occ==0` 后 `cmd_valid=1` 持续而 `cmd_fire` 恒 0：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_td1_cycle.wawk trace=wave/20261211_StreamLifo_t_d1.fst ts0=370 n=6 map=occupancy:occ,cmd_valid:cmd_v,cmd_fire:cmd_f -->
```wavedrom
{signal: [
  {name: "clk",       wave: "p....."},
  {name: "occupancy", wave: "===...", data: ["2", "1", "0"]},
  {name: "cmd_valid", wave: "1....."},
  {name: "cmd_fire",  wave: "1.0...", node: "..a..."}
],
  edge: ["a occ=0 起 cmd 保持 valid=1 但 fire=0：空弹被当拍阻塞，无虚假出栈"]
}
```

### 证据 2：T-D6 缺失的 rsp 是复位废弃的在途读，而非 DUT 漏响应

| 项 | 内容 |
|-----|------|
| wawk 程序 | `doc/debug_archive/wawk/20261211_StreamLifo_td6_reset_partition.wawk` |
| 波形副本 | `doc/debug_archive/wave/20261211_StreamLifo_t_d6.fst`（1132 B，mtime 2026-12-11 19:35:36；源 `simWorkspace/StreamLifoSimEnv/T_D6/wave.fst`） |
| 重跑命令 | 同上格式跑 `"T-D6 中途复位废弃在途"` → `cp` → `wawk … 20261211_StreamLifo_t_d6.fst`（`print` 多参粘连无空格，故输出为 `41` ≡ `4`+`1`） |

真实输出（2026-12-11 19:35，与首版逐值相同）：

```
pushFire pre/post:41
cmdFire  pre/post:11
rspValid pre/post:01
stack_pointer max after reset:1
```

→ 复位前 4 笔 push / 1 笔 cmd fire，**该 cmd 在复位前未产出任何 rsp**（rrPre=0）；复位后 `stack_pointer` 峰值仅为 1（复位清零后再 push 一笔），证明 DUT 按设计 §5/spec R5 将落在读窗口内的命令**正确废弃**。故账本差值 4↔1 来自复位丢弃的 1 笔在途（push 已计、rsp 永不到），不是 DUT 丢响应。

**逐拍波形图（转录源 `wawk/20261211_StreamLifo_td6_cycle.wawk`，ts=200..280）**——复位沿：旧账本的在途 cmd 被合法废弃，`stack_pointer` 同步归 0：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_td6_cycle.wawk trace=wave/20261211_StreamLifo_t_d6.fst ts0=200 n=9 map=occupancy:occ,reset:rst,stack_pointer:sp,push_fire:push_f,cmd_fire:cmd_f,rsp_valid:rsp_v -->
```wavedrom
{signal: [
  {name: "clk",           wave: "p........"},
  {name: "reset",         wave: "0..1....0", node: "...b...."},
  {name: "occupancy",     wave: "====.....", data: ["3", "4", "3", "0"]},
  {name: "stack_pointer", wave: "====.....", data: ["3", "4", "3", "0"]},
  {name: "push_fire",     wave: "10......."},
  {name: "cmd_fire",      wave: "010......", node: ".a......"},
  {name: "rsp_valid",     wave: "0........"}
],
  edge: ["a->b ts=210 弹出 cmd（a）后尚未返回 rsp，就在 b 处遇复位：该笔 rsp 永远不会出现，属合法废弃"]
}
```

**逐拍波形图（同程序，ts=360..400）**——复位释放后的重新起算：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_td6_cycle.wawk trace=wave/20261211_StreamLifo_t_d6.fst ts0=360 n=5 map=occupancy:occ,push_fire:push_f,cmd_fire:cmd_f,rsp_valid:rsp_v -->
```wavedrom
{signal: [
  {name: "clk",       wave: "p...."},
  {name: "occupancy", wave: "===..", data: ["0","1","0"]},
  {name: "push_fire", wave: "10..."},
  {name: "cmd_fire",  wave: "010.."},
  {name: "rsp_valid", wave: "0..10"}
]}
```

→ 复位后 push/cmd/rsp 各自独立成一条完整链（第 1 笔 push→cmd→N=2 拍后 rsp），所以 finish 守恒必须按「自上次复位以来」增量核算，而非全局累计。

### 证据 3（首版写法，已被证据 4/5 补强）

原段落仅引用日志（`runner_T-D3_*.log` L19-22、`runner_T-C1_角配置_depth2_N2.log` L19-20 的「复位检查通过→watchdog 零握手行」），配合证据 1 做**排除法推断**。该写法只能证明「DUT 边界契约无违例」，**不能直接证明 test 计数与 DUT 真实占用分歧在哪一拍**——门禁规则 1 要求的是直接实证，因此本段降级为辅助证据，由下面的证据 4/5 接替。

### 证据 4（补做）：缺陷 1 的直接波形实证——test 计数与 DUT 占用分歧拍可定位

复现方式：新建 `src/test/scala/libext/fifo/StreamLifoDiagTest.scala`（**证据生成专用套件，不进 smoke/nightly/full**），把 buggy 的 `pushed` 累计计数与 `waitOcc(k)` 原样重跑，仅把死等改成有界轮询（40 拍）以让波形走完。运行 `T-DIAG1 缺陷1复现-push累计冒充栈内存量`（doSim 名 `T_D_DIAG1`，seed=4）→ FST 立即 `cp` 留存。

| 项 | 内容 |
|-----|------|
| wawk 程序 | `doc/debug_archive/wawk/20261211_StreamLifo_tdiag1_counting.wawk` |
| 波形副本 | `doc/debug_archive/wave/20261211_StreamLifo_t_diag1.fst`（1292 B，mtime 2026-12-11 17:09:34） |
| 平台日志 | `simWorkspace/logs/StreamLifo_T-DIAG1.log`、`runner_T-DIAG1.log` |

Scala 侧分歧行（真实输出）：

```
[t=       210] BUGGY-CHECK k=2 testCount=2 realOcc= 2 waitOccReached=true
[t=       630] BUGGY-CHECK k=4 testCount=4 realOcc= 3 waitOccReached=false
[t=      1060] BUGGY-CHECK k=7 testCount=7 realOcc= 5 waitOccReached=false
[t=      1110] BUGGY-CHECK 收尾 realOcc= 5 pushFire=9 cmdFire=4
```

wawk 波形侧独立核对（真实输出）：

```
cycles=105 occMax=5 cyclesWithOcc4=2(tFirst=650) cyclesWithOcc7=0(tFirst=0)
k4-window: cycles=40 occIs3=40 occIs4=0
pushFire=9 cmdFire=9 sameCycleBothFire=4 netOcc(pf-cf)=0
```

→ ① **k=4 等待窗口 40 拍内 occupancy 恒为 3（40/40），occ==4 拍数 0**；全局首次 occ==4 出现在 t=650，即窗口结束之后（k=7 的填充段）——`waitOcc(4)` 当时等的是不可达值，watchdog 成因在 test 侧计数而非 DUT 占用异常。② **occ==7 全程 0 拍、occMax=5** → `waitOcc(7)` 绝对不可达。③ **同拍双 fire 4 拍**且 `pf-cf=0`：pop+push 净占用 0，正是「push 累计 ≠ 栈内存量」的波形对应；DUT 侧账自洽（checker 的 `occ == refStack.size` 全程无违例）。

**逐拍波形图（转录源 `wawk/20261211_StreamLifo_tdiag1_cycle.wawk`，ts=190..260）**——分歧形成段：ts=230..620 之间每行输出均为 `occ=3 push_v=0 push_f=0`（共 40 拍，已由上方统计行 `k4-window: cycles=40 occIs3=40 occIs4=0` 逐拍确认）：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_tdiag1_cycle.wawk trace=wave/20261211_StreamLifo_t_diag1.fst ts0=190 n=8 map=occupancy:occ,push_valid:push_v,push_ready:push_r,push_fire:push_f,cmd_valid:cmd_v,cmd_fire:cmd_f -->
```wavedrom
{signal: [
  {name: "clk",        wave: "p......."},
  {name: "occupancy",  wave: "==..=...", data: ["1", "2", "3"]},
  {name: "push_valid", wave: "101.0..."},
  {name: "push_ready", wave: "1......."},
  {name: "push_fire",  wave: "101.0...", node: "...a...."},
  {name: "cmd_valid",  wave: "0.10...."},
  {name: "cmd_fire",   wave: "0.10...."}
],
  edge: ["a ts=220 第 4 次 push fire，而 cmd_fire 已在 ts=210 抵消 1 笔 → 该沿采样的 occupancy 只到 3，test 侧 pushed 却为 4"]
}
```

**逐拍波形图（同程序，ts=600..670）**——窗口结束到全局首次 `occ==4`：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_tdiag1_cycle.wawk trace=wave/20261211_StreamLifo_t_diag1.fst ts0=600 n=8 map=occupancy:occ,push_valid:push_v,push_ready:push_r,push_fire:push_f,cmd_valid:cmd_v,cmd_fire:cmd_f -->
```wavedrom
{signal: [
  {name: "clk",        wave: "p......."},
  {name: "occupancy",  wave: "=....==.", data: ["3", "4", "5"], node: ".....a.."},
  {name: "push_valid", wave: "0..1..0."},
  {name: "push_ready", wave: "1......."},
  {name: "push_fire",  wave: "0..1..0."},
  {name: "cmd_valid",  wave: "0..10..."},
  {name: "cmd_fire",   wave: "0..10..."}
],
  edge: ["a ts=650 才是全局首次 occupancy==4，比 k=4 等待窗口结束（ts=620）晚 3 拍"]
}
```

→ test 在 `pushed(累计)=4` 时进入 `waitOcc(4)`，而波形显示窗口内 `occupancy` 恒为 3 → 阻塞版即在此永挂（原 T-D3 watchdog 根因）。缺陷定性在 test 侧记账，不在 DUT。

### 证据 5（补做）：缺陷 2 的直接波形实证——沿前快照滞后导致多写一笔并死等

复现方式：同套件 `T-DIAG2 缺陷2复现-while读沿前快照填满多写一笔`（doSim 名 `T_D_DIAG2`，seed=12），保留 `while (io.occupancy.toInt < depth)` 判据原样，把阻塞 `pushOne` 换成「写入→走一拍→最多 31 拍看 ready」的有界版。

| 项 | 内容 |
|-----|------|
| wawk 程序 | `doc/debug_archive/wawk/20261211_StreamLifo_tdiag2_filllag.wawk` |
| 波形副本 | `doc/debug_archive/wave/20261211_StreamLifo_t_diag2.fst`（1272 B，mtime 2026-12-11 19:34:18） |
| 平台日志 | `simWorkspace/logs/StreamLifo_T-DIAG2.log`、`runner_T-DIAG2.log` |

Scala 侧逐笔行（真实输出，节选 1/8/9）：

```
BUGGY-CHECK attempt= 1 fired=true  occSnapshot= 0 stallCycles=0
BUGGY-CHECK attempt= 8 fired=true  occSnapshot= 7 stallCycles=0   ← fire 沿读得旧快照（滞后 1 拍）
BUGGY-CHECK attempt= 9 fired=false occSnapshot= 8 stallCycles=30  ← 多写的第 9 笔：ready 恒 0
BUGGY-CHECK 结论 attempts=9 depth=8 fired=8 多写第9 笔死等 30 拍
```

wawk 波形侧独立核对（真实输出）：

```
cycles=53 pushFire=8 occMax=8 fireAtFull=0
stall(valid&&!ready)=31 of which occ==depth:31 firstStallTS=250
```

→ ① DUT 侧 **push_fire 恰为 depth=8、满拍 fire=0**，且 31 个 `valid&&!ready` 拍**全部** occ==depth → 反压契约无违例，被拒的第 9 笔是 test 多写的。② 第 8 笔 fire 沿读到的快照仍是 7，直接实证 §14「wake 后读=沿前快照」使 `while (occupancy < depth)` 必然多跑一轮；阻塞版 `pushOne` 在此永挂（原 T-C1×4 watchdog 根因）。③ wawk 31 拍 vs Scala 30 拍的差 1 为边界拍计法口径（wawk 含写入当拍 `firstStallTS=250`，Scala 从首个等待沿起计），不影响结论。

**逐拍波形图（转录源 `wawk/20261211_StreamLifo_tdiag2_cycle.wawk`，ts=220..290；stall 段自 ts=250 起持续到 ts=300+，共 31 拍）**——第 8 笔 fire 沿读得旧快照 7，多写的第 9 笔在满态 stall：

<!-- wavedrom-verify: prog=wawk/20261211_StreamLifo_tdiag2_cycle.wawk trace=wave/20261211_StreamLifo_t_diag2.fst ts0=220 n=8 map=occupancy:occ,push_valid:push_v,push_ready:push_r,push_fire:push_f -->
```wavedrom
{signal: [
  {name: "clk",        wave: "p......."},
  {name: "occupancy",  wave: "====....", data: ["5", "6", "7", "8"], node: "..c....."},
  {name: "push_valid", wave: "1......."},
  {name: "push_ready", wave: "1..0....", node: "...d...."},
  {name: "push_fire",  wave: "1..0....", node: "..e....."}
],
  edge: ["c test 在 c 沿读得 occupancy=7 < depth=8 → 判定还需再写，发起第 9 笔", "e->d e 沿实际已接收第 8 笔（8/8 满），但沿前快照仍是 7；d 起 ready=0，第 9 笔永不被接收"]
}
```

→ 沿前快照滞后 1 拍（§14）直接可见：`push_fire=1` 的沿上 `occupancy` 仍是 fire 前的值。`while (occupancy < depth) pushOne()` 因此必然多跑一轮，阻塞版 `pushOne` 在 d 段永挂（原 T-C1×4 watchdog 根因）。

## 根因与改动（文件 + 行号 + 前后片段）

### 缺陷 1（T-D3）：用 push 累计计数冒充栈内存量（证据 4）

`src/test/scala/libext/fifo/StreamLifoTest.scala`（T-D3，L104-119）
同拍双 fire 是 pop+push 净 0，而原 `pushed` 计数每轮 +1 → 高估 1 笔/轮（3 轮后高估 3），
后续 `waitOcc(k)` 等待一个永不出现的占用值 → watchdog。

```scala
// 改前
var pushed = 1
...
  assert(pf && cf, s"occ=$k 同拍双 fire 应双双成立")
  pushed += 1
// 改后（栈内存量语义：同拍双 fire 后不变）
var inStack = 1
...
  assert(pf && cf, s"occ=$k 同拍双 fire 应双双成立")
```

排空笔数随之校正：满拍 `driveCycle` 已弹 1 笔 → 余 7，`dut.cmdN(7)` 保持原值（曾误改 8，经 §14 尾拍规则复核：`driveIdle()` 的写入下一沿才生效，其间不再 fire）。

### 缺陷 2（T-C1×4）：`while` 读沿前快照 occupancy 填满 + `cmdN(d)` 计数差 1（证据 5）

`src/test/scala/libext/fifo/StreamLifoTest.scala`（`cornerSkeleton`，L277-302）
`io.occupancy.toInt` 在 wake 后读得**沿前快照**（§14 已源码核实），循环判定滞后 1 拍 → 满后仍多写 1 笔 `pushOne` 阻塞；且满拍 `driveCycle` 已弹 1 笔，`cmdN(d)` 最后一笔 `cmdOne` 等待 occ>0 永不到来。

```scala
// 改前
while (dut.io.occupancy.toInt < d) dut.pushOne(0x950)
...
dut.cmdN(d)
// 改后（固定笔数填满 + 满拍已弹 1）
for (i <- 0 until d) dut.pushOne(0x950 + i)
...
dut.cmdN(d - 1)
```

同时把「occ 快照滞后」纪律写为代码注释，供后续 case 复用。

### 缺陷 3（T-D6）：finish 守恒未处理复位废弃在途（证据 2）

`src/test/scala/libext/fifo/StreamLifoSimEnv.scala`（L61-67 新增基线、L215-219 `resetModel`、L274-277 `finish`）
复位会合法废弃在途 cmd，其 push fire 留在旧账本 → 全局 `push == rsp + 残余` 跨复位不成立（证据 2 实证）。改为**自上次复位以来的增量守恒**：

```scala
// 改前
def resetModel(): Unit = { refStack.clear(); pending.clear() }
check(totalPushFire == totalRsp + refStack.size, ...)
check(totalCmdFire == totalRsp, ...)
// 改后
def resetModel(): Unit = {
  refStack.clear(); pending.clear()
  pushBase = totalPushFire; cmdBase = totalCmdFire; rspBase = totalRsp
}
check(totalPushFire - pushBase == totalRsp - rspBase + refStack.size, ...)
check(totalCmdFire - cmdBase == totalRsp - rspBase, ...)
```

覆盖率账本（bins/cg）保持累计不重置——复位前样本仍是合法覆盖点。

## 改后验证结果（真实运行）

逐例隔离重跑（`./run_lifo_tests.sh rerun ...`，日志 `simWorkspace/logs/runner_*.log`）：

| 用例 | 结果 | 关键账本 |
|------|------|---------|
| T-D3 中间水位同拍与边界判定表 | **PASS** | pushFire=12 cmdFire=12 rsp=12 残余=0，CV 95.83%（定向不判 goal） |
| T-D6 中途复位废弃在途 | **PASS** | pushFire=5 cmdFire=2 rsp=1 残余=0（与波形分区 4+1/1+1/0+1 一致） |
| T-C1 角配置 depth2 N2 | **PASS** | 6/6/6，CV 80.21% |
| T-C1 角配置 depth8 N3 | **PASS** | 13/13/13，CV 78.13% |
| T-C1 角配置 depth8 N4 | **PASS** | 13/13/13，CV 81.25% |
| T-C1 角配置 depth16 N2 | **PASS** | 21/21/21，CV 80.21% |

重跑后 T-D6 账本与波形分区计数逐值吻合，交叉验证闭环。
