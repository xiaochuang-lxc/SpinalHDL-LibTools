# Design

## Context

动机见 proposal.md - Why。行为契约见 specs/ram-lifo/spec.md。本 change 经历一次架构转向（2026-12-11 用户裁决）：前一版"栈顶缓存+头部插入队列+预取"方案整体废弃，采用 read-on-pop 命令/响应式。约束现状：

- 工程已有 RAM+指针范式（`libext.fifo.MultiChannelFifo`）与读延迟构件（`MemExpand`/`MemWriteFirst`，均带 write-first 旁路）——本设计**均不复用**，理由见 D3
- SpinalHDL 1.11.0 `Mem.readSync` 的 readUnderWrite 行为已按本工程同版本 sources.jar 源码核实（引用见 D2）
- 工程编码约定：SpinalConfig 三件套、when/elsewhen 显式优先级、关键路径寄存器输出、2 幂免回绕、main 不混仿真代码

## Goals / Non-Goals

**Goals:**

- 单时钟域 RAM LIFO：push Stream / popCmd Stream / popRsp Flow，readLatency ≥ 2 参数化
- 严格 LIFO：pop 线性化点 = cmd fire，rsp 交付 cmd 拍采样值，在途数据不受后续 push 影响
- 稳态 cmd/rsp/push 各 1/cycle，控制逻辑最小化（sp 计数 + 写地址 mux + Delay 链）

**Non-Goals:**

- 不做 popRsp 反压（Flow 契约：下游每拍必收；需要反压的场景属另一设计，见 D4 被否决项）
- 不做跨时钟域、flush、多栈共享 RAM
- 不做 FWFT 单 Stream pop（接口语义已裁决为 cmd/rsp）
- readLatency = 1 不在参数域（沿用用户裁决；架构本身对 L=1 亦成立，放开须另立 change）

## Decisions

### D1 架构：read-on-pop 命令/响应（否决队列+预取）

pop 拆为 popCmd（Stream，仅握手）与 popRsp（Flow，无反压）。cmd fire 当拍发读、sp--；rsp.valid = Delay(cmd.fire, N)，数据走 readSync + Delay(N-1) 链。读流水每拍可发、按序返回，稳态 1/cycle 天然成立，无需信用计数。

被否决方案：
- **队列+预取（前一版方案）**：为把读延迟藏进 FWFT Stream 语义，付出队列/tag 匹配/前沿计数/发射松弛等复杂度，且 gap 检查发现发射条件、同拍组合等多处需精化。用户裁决接受"延迟暴露在 rsp 上"的接口语义后，整套复杂度失去存在理由（避免过度设计原则）
- **单 Stream pop + outstanding=1**：valid 滞后 N 拍且吞吐仅 1/N，不满足稳态 1/cycle
- **rsp 可反压（Stream）**：rsp stall 须停发 cmd，需 outstanding 信用 + ≥N+1 深输出缓冲——把队列复杂度从 rsp 侧请回一半；用户裁决下游可每拍必收，否决

### D2 RAM 策略：readSync + 显式 readFirst（源码核实，1.11.0）

`mem.readSync(sp-1, popCmd.fire, readUnderWrite = readFirst)`，写端口唯一（`mem.write`），同时钟域。核实结论：

- `readSync` 签名含 readUnderWrite 参数（Mem.scala:295）；readFirst policy 定义（Mem.scala:57）
- 发射条件 `allowReadSyncReadFirst`：无 readWriteSync 端口、恰好 1 个写端口、readFirst 读与写同时钟域（ComponentEmitterVerilog.scala:1401）——本设计全部满足
- 满足时读语句发射进**与写同一 always 块、位于写之前**（ComponentEmitterVerilog.scala:1414–1423），同为非阻塞赋值 → 同拍同地址碰撞保证返回旧值
- 默认 `dontCare` 读写分块发射（:1500），综合行为工具相关——**禁止用默认值**
- `readSync(writeFirst)` 直接 SpinalError（:1496），官方路径不支持

### D3 语义裁决：在途 pop 用旧值，WriteFirst 明确排除（线性化论证）

popCmd fire 是 pop 的线性化点，rsp 必须交付该拍栈顶值。t0 cmd 后、t0+N 前的 push 线性化在后，其数据属新元素；若 rsp 返回新值则因果倒置、旧元素丢失（弹出多重集 ≠ 压入多重集）。场景矩阵：

```
S1 同拍 push+pop:  读写同地址 sp-1 (槽复用), 需旧值 --> readFirst 覆盖
S2 pop 先 push 后: 读在 t0 沿已采样定格, t1 写只改 mem 阵列追不上 --> 天然旧值
S3 push 先 pop 后: 读采样时新值已在 mem --> 天然新值 (本就该读新值)
S4 多在途穿插 push: 任何与在途读相撞的写必晚于该读的 cmd 承诺
                   (push 写地址=sp, sp 须先被 pop 减到该地址) --> 归纳同 S2
```

**WriteFirst 旁路（MemExpand/MemWriteFirst）在此有害而非冗余**：S2 中旁路按地址命中会把已承诺的旧值替换成新 push 数据，破坏 LIFO 序并丢元素。判据：write-first 适用于"同一逻辑 entry 更新、读应见最新"（BitMap 场景）；LIFO 槽复用是"同物理地址承载不同逻辑元素"，逻辑身份不同，策略相反。故零 memext 依赖。

### D4 数据通路与握手

```
stack_pointer_next = 同拍收发 ? stack_pointer : push.fire ? +1 : cmd.fire ? -1 : 保持  (次态聚合一次, 供指针/标志复用)
stack_pointer := stack_pointer_next
push fire:  mem.write(waddr, push.payload, push.fire)
            waddr = (popCmd.fire ? stack_pointer-1 : stack_pointer).resize(log2Up(depth))   (同拍收发复用被弹槽)
cmd fire:   readSync((stack_pointer-1).resize(log2Up(depth)), cmd.fire, readFirst)
rsp:        valid = Delay(cmd.fire, N, init=False);  payload = readSync 输出 + Delay(N-1)
occupancy = stack_pointer
push_ready_flag = RegNext(!stack_pointer_next.msb, True)   (2 幂边界: 满⟺最高位, 免全宽比较器; 取反在 D 端)
cmd_ready_flag  = RegNext(stack_pointer_next.orR, False)   (空⟺全 0)
push.ready = push_ready_flag;  cmd.ready = cmd_ready_flag  (纯寄存器输出, 次态派生, 端口后零组合)
```

- **ready 寄存器输出必须由次态派生**：push_ready_flag/cmd_ready_flag 与指针同沿更新（push_ready_flag(t)==!stack_pointer(t).msb），当拍语义不变；取反放寄存器 D 端，端口后零组合；**禁止对现态译码直接 RegNext**——滞后一拍会在 sp 到达 depth 当拍仍收 push → 溢出（前版 gap 检查 G2 教训的精化：禁的是现态打拍，次态派生寄存是正确形态）
- 满/空判定用 msb/orR 位运算（指针范围 [0,depth] 且 depth 2 幂），与工程"符号/零检测用位运算"约定同源；非 2 幂 depth 时 msb 判满不成立（参数域已排除）
- **地址必须显式 resize**：stack_pointer 为 log2Up(depth)+1 位，Mem 端口地址位宽是硬检查（`address.getWidth != addressReq → PendingError`，Mem.scala:870/763，1.11.0 已核实）
- stack_pointer=0 时减 1 回绕为 depth-1，但 enable=cmd.fire=0 门控，无读发生、无害（注释说明，免 DV 误判）
- 写地址 mux 选择信号含 popCmd.fire，属数据路径，不违反 Stream valid 规则
- rsp 按 cmd 顺序一一对应（读流水保序 + Delay 链），无重排逻辑

### D5 参数与接口

```scala
case class StreamLifoConfig[T <: Data](dataType: HardType[T], depth: Int, readLatency: Int)
require(readLatency >= 2, "readLatency must be >= 2 (block RAM region)")
require(depth >= 2 && isPow2(depth), "depth must be power of 2")

io: push = slave Stream(T); popCmd = slave(Event); popRsp = master Flow(T)
    occupancy = out UInt(log2Up(depth)+1 bits)
```

组件名 `StreamLifo`，落位 `src/main/scala/libext/fifo/StreamLifo.scala`，伴生 object apply 工厂。2 幂判定用库函数 `isPow2`（core Misc.scala:72，bitCount==1，已核实）；无 payload 命令握手用 `Event`（= Stream[NoData]，lib.scala:16/19，已核实），不用 Stream(Bool())  dummy payload。复位：sp 与 rsp valid 链清零；RAM 免初始化（读地址 sp-1 < sp，只会读到已写单元；空栈 cmd.ready=0 不发读）。

### D6 编码与交付约定

SpinalConfig 三件套（nameWhenByFile=false / genLineComments=true / mergeSyncProcess=false）；when/elsewhen 显式优先级；Delay/RegNext 返回值单独 val 命名；中文分块注释。设计文档 `doc/design/StreamLifo.md` 随本 change 重写落盘；仿真代码一律 test 侧（spinal-dv 范式）。

## Risks / Trade-offs

- [popRsp 无反压：下游违约（某拍不收）即丢数据] → Flow 契约写入 spec 与文档端口表；DV 环境恒收；集成侧责任显式声明
- [readFirst 发射条件被破坏（如后续加第二写端口或 readWriteSync）会 SpinalError 或退化 dontCare] → 耦合约束 C2 记录；改动端口结构须重核发射产物
- [读延迟暴露：cmd 到 rsp 固定 N 拍，消费者须按延迟建模] → spec 延迟计数场景固化口径（t0 读使能 → t0+N 数据有效，墙钟拍）
- [rsp.valid 用 Delay(cmd.fire, N)：N 较大时移位链面积线性增长] → N 为 block RAM 延迟量级（2~4），可接受；不用计数器方案省面积但增控制，YAGNI
- [同拍收发写地址 mux 在 push 数据路径上多一级选择] → 输出进 mem 写端口寄存器，时序可接受；若综合紧张可评估 waddr 用 sp_next 复用（须重核 C1）

## Migration Plan

纯新增模块，无存量迁移。本 change 工件相对前版（队列方案）为整体改写，前版未产生任何 RTL 代码，无代码回滚需求。

## Open Questions

（无——接口形态（Flow rsp）、readLatency 域（≥2）、旧值语义（线性化论证）均已裁决；DV 记分板按 cmd fire 绑定预期值建模，属实现细节）