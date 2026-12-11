# StreamLifo 设计文档

> RAM 背书的命令/响应式 LIFO（栈）模块。本文档记录"为什么/契约/假设"；代码注释记录"是什么/怎么做"，两者互补不替代。
> 状态：架构定稿（编码前落盘）。2026-12-11 整体改写：前版"队列+预取"方案废弃，采用 read-on-pop 命令/响应式（用户裁决）。实现迭代须同步更新本文档。

## 1. 规范来源与范围

**规范来源**：
- OpenSpec change `ram-lifo`：`openspec/changes/ram-lifo/specs/ram-lifo/spec.md`（7 条需求、16 个场景，2026-12-11 方案 A 改写版）
- 架构决策：`openspec/changes/ram-lifo/design.md` D1–D6（探索会话 2026-12-10/11，用户裁决记录见 §7）
- 源码核实：SpinalHDL 1.11.0（本工程同版本 sources.jar），引用见 §4.2

**范围内**：
- 单时钟域 RAM LIFO：push Stream / popCmd Stream / popRsp Flow / occupancy
- 严格 LIFO：pop 线性化点 = cmd fire，在途数据不受后续 push 影响
- readLatency ≥ 2 参数化（block RAM 区间），稳态 cmd/rsp/push 各 1/cycle

**范围外**：
- popRsp 反压（Flow 契约，下游每拍必收）
- 跨时钟域、flush/清空、多栈共享 RAM
- FWFT 单 Stream pop、readLatency = 1（架构对 L=1 亦成立，放开须另立 change）

## 2. 接口与协议

### 2.1 端口清单

| 端口 | 方向/类型 | 位宽 | 说明 |
|------|-----------|------|------|
| `push` | slave Stream(T) | dataType | 压入元素；`push.ready = push_ready_flag` 纯寄存器输出（次态派生，见 C5） |
| `popCmd` | slave Event（= Stream[NoData]） | 无 payload | 弹出命令，仅 valid/ready 握手；`cmd.ready = cmd_ready_flag` 纯寄存器输出（次态派生） |
| `popRsp` | master Flow(T) | dataType | 弹出数据，**无反压**；cmd fire 后第 N 拍 valid |
| `occupancy` | out UInt | log2Up(depth)+1 | 逻辑占用数 = stack_pointer，cmd fire 即减（不等 rsp） |
| clk / reset | ClockDomain 隐含 | — | 单时钟域，同步复位 |

### 2.2 协议选择理由

- push 需满反压 → Stream。
- pop 拆 cmd/rsp：读延迟 N 拍暴露在 rsp 延迟上而非握手路径上。cmd 需空栈反压且无数据 → `Event`（Stream[NoData]，lib.scala:16/19，仅 valid/ready，免 dummy payload）；rsp 无反压 → Flow，省去信用计数与输出缓冲（裁决见 §4.1 D1）。
- occupancy 用 out 端口：状态指示非事件流，消费者按需采样。

### 2.3 握手语义解读（契约，DV 按此建模）

- **线性化点**：popCmd fire 即该次 pop 的逻辑完成时刻；rsp 交付**该拍栈顶采样值**。cmd 之后、rsp 之前的 push 不影响该 rsp（严格 LIFO，论证见 §4.3）。
- **延迟计数口径**：readLatency = N 指模块呈现的"cmd fire（读使能）拍 t0 → rsp.valid 拍 t0+N"墙钟拍延迟，建模为 readSync 固有 1 拍 + Delay(N-1) 输出寄存；综合工具是否将 Delay 级吸收进 BRAM 输出寄存器属工具相关，功能契约在任何实现下成立。
- **rsp 契约**：Flow 无反压，下游 MUST 每拍可收；违约即丢数据（集成侧责任）。rsp 按 cmd fire 顺序一一对应，无重排。
- **同拍 push+popCmd**：occupancy ∈ [1, depth-1] 允许同拍 fire；pop 拿旧栈顶，push 复用被弹槽（写地址 stack_pointer-1）成新栈顶，occupancy 净 0。full 时 push.ready=0、empty 时 cmd.ready=0，均为当拍语义（次态派生的寄存标志，与指针同沿更新）。
- **吞吐**：占用充足时 cmd 每拍可发，rsp 流水每拍交付；push 每拍可收；同拍并行不互斥。

## 3. 模块层次

单 Component，内部按 Area 分组（同时钟域逻辑分组，零开销）：

```
StreamLifo (Component)  src/main/scala/libext/fifo/StreamLifo.scala
├── pointer Area    stack_pointer 计数(occupancy)、次态聚合 mux、full/empty 次态派生寄存标志、waddr mux
├── mem             Mem(dataType, depth)  1 写端口 + 1 readSync(readFirst) 读端口
└── rsp Area        rsp.valid = Delay(cmd.fire, N)、数据 Delay(N-1) 链
```

文件清单与职责：

| 文件 | 职责 | 阶段 |
|------|------|------|
| `src/main/scala/libext/fifo/StreamLifo.scala` | Config + Component + apply 工厂，main 纯净（无 simPublic/sim import），零 memext 依赖 | DE |
| `doc/design/StreamLifo.md` | 本文档 | DE |
| `src/test/scala/libext/fifo/`（SimEnv/Test） | 仿真平台与用例，SimEnv 继承 DUT | DV（spinal-dv） |
| `doc/verif_plan/StreamLifo.md` | 验证计划 | DV |

## 4. 关键设计决策与折中

### 4.1 决策记录（对应 design.md D1–D6）

| # | 决策 | 理由 | 被否决方案及理由 |
|---|------|------|------------------|
| D1 | read-on-pop 命令/响应，rsp Flow | 读延迟暴露在 rsp 上，控制逻辑最小（stack_pointer + waddr mux + Delay 链）；读流水按序返回，稳态 1/cycle 天然成立 | 队列+预取（前版）：为 FWFT 语义付出队列/tag/信用/发射松弛复杂度，接口语义放宽后失去存在理由；单 Stream pop outstanding=1：吞吐 1/N；rsp Stream 可反压：需信用+≥N+1 缓冲，复杂度回潮 |
| D2 | readSync 显式 readFirst | 同拍槽复用碰撞必须返回旧值；源码核实发射器保证（§4.2） | 默认 dontCare：读写分块、综合行为工具相关，不可依赖；readSync(writeFirst)：SpinalError 不支持 |
| D3 | 在途 pop 用旧值，WriteFirst 排除 | 线性化论证（§4.3）；旁路在 S2 场景会替换已承诺数据，破坏 LIFO 序并丢元素 | MemExpand/MemWriteFirst 旁路：解决"同一逻辑 entry 更新"（BitMap），本设计是"同物理地址不同逻辑元素"，策略相反 |
| D4 | ready 寄存器输出由次态派生（msb/orR 判满/空）；waddr = cmd.fire ? stack_pointer-1 : stack_pointer | 对现态译码直接 RegNext(!full) 会滞后一拍，满当拍仍收 push → 溢出；次态派生标志与指针同沿更新，当拍语义不变；槽复用保证 occupancy 守恒 | 现态译码直接打拍：边界溢出/欠收；全宽比较器：2 幂下 msb/orR 即可，比较器冗余 |
| D5 | 参数域 N≥2、depth 2 幂≥2 | 用户裁决覆盖 block RAM；2 幂 stack_pointer 免回绕比较 | — |
| D6 | SpinalConfig 三件套 + 工程编码约定 | nameWhenByFile=false / genLineComments=true / mergeSyncProcess=false；when/elsewhen 显式优先级；Delay/RegNext 返回值单独 val 命名 | — |

### 4.2 readFirst 源码核实（1.11.0，本工程 sources.jar）

- `readSync(address, enable, readUnderWrite = dontCare, ...)` 签名：Mem.scala:295；`readFirst` policy：Mem.scala:57
- 发射条件 `allowReadSyncReadFirst`：无 readWriteSync 端口 && 恰好 1 个写端口 && readFirst 读与写同时钟域（ComponentEmitterVerilog.scala:1401）——本设计满足
- 满足时读语句发射进与写同一 always 块、位于写之前（:1414–1423），非阻塞赋值 → 同拍同地址返回旧值
- 默认 dontCare 读写分块（:1500）；readSync(writeFirst) SpinalError（:1496）

### 4.3 语义论证：为什么在途 pop 必须用旧值（线性化）

popCmd fire 是 pop 的线性化点，rsp 必须交付该拍抽象栈顶。t0 cmd 后、t0+N 前的 push 线性化在后，属新元素；rsp 若返回新值则因果倒置（pop 返回了 pop 之后才存在的元素），且旧元素被覆盖丢失（弹出多重集 ≠ 压入多重集）。场景矩阵：

```
S1 同拍 push+cmd:   读写同地址 stack_pointer-1 (槽复用), 需旧值 --> readFirst 覆盖
S2 cmd 先 push 后:  读在 t0 沿采样定格, t1 写只改 mem 阵列追不上 --> 天然旧值
S3 push 先 cmd 后:  读采样时新值已在 mem --> 天然新值 (本就该读新值)
S4 多在途穿插 push: 与在途读相撞的写必晚于该读的 cmd 承诺
                    (push 写地址=stack_pointer, 须先被 cmd 减到该地址) --> 归纳同 S2

==> 全窗口由"采样定格 + readFirst"覆盖, 零旁路逻辑
==> WriteFirst 旁路在 S2 按地址命中会替换已承诺数据 --> 有害, 明确排除
```

判据：旁路策略取决于**逻辑身份/线性化顺序**，不是物理地址相撞。write-first 适用于同一逻辑 entry 的更新（BitMap）；LIFO 槽复用是同地址承载不同元素，策略相反。

### 4.4 时序-功能耦合约束（改动前提须重核）

| # | 约束 | 依赖前提 | 改动后果 |
|---|------|----------|----------|
| C1 | waddr mux 选择含 popCmd.fire（同拍复用 stack_pointer-1）；地址显式 resize(log2Up(depth))（Mem 端口位宽硬检查，Mem.scala:870/763） | 数据路径 mux，输出进 mem 写端口；cmd.valid 不依赖 ready；stack_pointer=0 时减 1 回绕由 enable=0 门控 | 改用其他地址复用方案须重核同拍/满/空边界；去 resize 会 elaboration PendingError |
| C2 | readFirst 发射形态 | 恰好 1 写端口、无 readWriteSync、读写同时钟域 | 加端口/改结构 → SpinalError 或退化 dontCare，须重核生成产物 |
| C3 | rsp 无反压契约 | 下游每拍必收 | 下游违约即丢数据；要反压须另设计（信用+缓冲） |
| C4 | 采样定格语义 | readSync 输出寄存器在 cmd 拍沿捕获，后续写不影响 | 读路径改异步读/旁路会破坏 S2 |
| C5 | ready 纯寄存器输出由**次态**派生：push_ready_flag=RegNext(!stack_pointer_next.msb, True)、cmd_ready_flag=RegNext(stack_pointer_next.orR, False)，与指针同沿更新（push_ready_flag(t)==!stack_pointer(t).msb）；取反在 D 端，端口后零组合；2 幂边界用 msb/orR 免全宽比较器 | 指针范围 [0, depth] 且 depth 2 幂；次态 mux 聚合一次供指针/标志复用 | 对现态译码直接 RegNext → 滞后一拍，满当拍溢出/空当拍虚假 cmd；非 2 幂 depth 时 msb 判满不成立 |

### 4.5 资源/时序折中说明

- rsp.valid/payload 为 Delay 链寄存器输出；ready 为次态派生的纯寄存器输出（push_ready_flag/cmd_ready_flag 两个 1-bit 寄存器，取反在 D 端、端口后零组合，等价不变量见 C5）；满/空判定用 msb/orR 位运算，无全宽比较器（折中原则①）。
- Delay(cmd.fire, N) 移位链面积随 N 线性增长；N 为 block RAM 量级（2~4），可接受，不上计数器方案（YAGNI）。
- RAM 推断 1W1R SDP；readFirst 形态读写同 always 块，综合工具按 read-first BRAM 推断（DV 以生成产物核对）。

## 5. 时钟/复位策略

- **时钟域**：单时钟域，无 CDC（readFirst 发射条件亦要求读写同域）。
- **复位**：同步复位；stack_pointer、push_ready_flag/cmd_ready_flag 与 rsp valid 链置安全态（RegInit/RegNext init：push_ready=True、cmd_ready=False）。
- **复位期间在途数据决策**：在途读直接废弃（valid 链清零），不做排空——复位语义即清空栈；RAM 残留数据不可达（stack_pointer=0 时 cmd.ready=0 不发读）。理由：栈内容属易失状态，无持久化契约，排空逻辑属过度设计。
- **RAM 初始化**：不需要。读地址 stack_pointer-1 < stack_pointer，只会读到已写单元；空栈不发读。

## 6. 参数配置

| 参数 | 类型 | 合法域 | 默认 | 说明 |
|------|------|--------|------|------|
| `dataType` | HardType[T] | 任意 Data | — | 元素类型 |
| `depth` | Int | ≥2 且 2 的幂 | — | 栈容量；2 幂 stack_pointer 免回绕比较，且满判定可用 msb |
| `readLatency` | Int | ≥2 | — | cmd→rsp 墙钟拍延迟（口径见 §2.3） |

require 约束（elaboration 期拒绝非法配置）：

```scala
require(readLatency >= 2, "readLatency must be >= 2 (block RAM region)")
require(depth >= 2 && isPow2(depth), "depth must be power of 2")
```

（2 幂判定用库函数 `isPow2`（core Misc.scala:72，bitCount==1，0/负数均 false，已核实 1.11.0）；isPow2(1)=true 故 depth≥2 仍须显式保留。前版 queueDepth 参数随队列方案废弃移除。）

## 7. 假设与开放问题

| # | 假设/裁决 | 采用理由 | 实证手段 | 裁决人 |
|---|-----------|----------|----------|--------|
| A1 | readSync(readFirst) 同拍同地址返回旧值 | 已源码核实（§4.2，1.11.0） | DV S1 用例 + 生成 Verilog 形态核对 | DE（已核实） |
| A2 | 错拍写不影响已采样数据（readSync 输出寄存器定格） | 同步读寄存器语义；core 已覆盖 | DV S2/S4 用例 + 波形 | DE/DV |
| A3 | rsp Flow 无反压、下游每拍必收 | 用户裁决（2026-12-11），省信用/缓冲 | spec 契约 + DV 环境恒收 | 用户（已裁决） |
| A4 | 在途 pop 用旧值（严格 LIFO） | 线性化论证（§4.3），用户探索确认 | spec"在途 pop 数据不受后续 push 影响"需求 | 用户（已裁决） |
| A5 | readLatency ≥ 2 | 用户裁决（2026-12-11），覆盖 block RAM | — | 用户（已裁决） |
| A6 | 架构转向：废弃队列+预取 | 用户裁决（2026-12-11）；接口语义放宽后前版复杂度失去理由 | 本 change 工件整体改写 | 用户（已裁决） |

**开放问题**：无阻塞项。

## 8. 已知限制

- **rsp 无反压**：下游某拍不收即丢数据；需要反压能力的场景不适用本模块（须另设计）。
- **!valid 期间 payload 未定义**：数据 Delay 链无条件移位、mem 输出寄存器无复位，valid 低时 payload 为旧值或 X；DV（iverilog X 态仿真）记分板必须仅在 valid 拍采样，波形 !valid 期间 payload 出 X 属预期。（DV 实证 2026-12-11 T-O1：Icarus 下复位后未 push 时 `popRsp.valid=0`、payload 读得 `0x90a1` 随机填充值，同 seed 多轮独立进程同值；见 `doc/run_archive/20261211_StreamLifo_nightly.md`）
- **空闲翻转功耗**：数据 Delay 链空闲时仍每拍翻转（N×width bit toggling）；门控可省功耗但加逻辑，YAGNI 不加。
- **读延迟暴露**：cmd→rsp 固定 N 拍，消费者须按延迟建模；不适合"发命令当拍要数"的场景。
- **occupancy 口径**：cmd fire 即减，rsp 未交付的元素已不计入占用——消费者不得以 occupancy 推断在途 rsp 数量。
- **未覆盖场景**：CDC、flush、多栈共享、L=1、非 2 幂 depth——范围外，扩展须另立 change 并重核 C2/C4。
- **时序代价**：waddr mux 一级选择门，ready 已寄存器输出；极端高频工艺需综合复核（C1 备选方案须重核边界）。