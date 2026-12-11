# Spec Delta

## Purpose

提供 RAM 背书的命令/响应式 LIFO 存储能力：以 Stream 握手接收元素与弹出命令，以无反压 Flow 在固定读延迟后交付弹出数据，保证严格后进先出顺序——在途 pop 的数据不受其后 push 影响。

## ADDED Requirements

### Requirement: Push 接收与容量反压

模块 SHALL 以 `push: Stream(T)` 接收元素；当且仅当占用数达到 `depth` 的当拍拉低 `push.ready`。每次 push fire 使占用数加 1。

#### Scenario: 正常压入

- **WHEN** 占用数小于 depth 且 push.valid 拉高
- **THEN** push.ready 为高，元素在 fire 拍被接收，occupancy 次拍加 1

#### Scenario: 满反压

- **WHEN** 占用数等于 depth
- **THEN** push.ready 当拍为低，push 数据不被接收，直至有 popCmd fire 释放空间

### Requirement: Pop 命令/响应契约

弹出 SHALL 拆分为 `popCmd: Event`（命令，无 payload，即 Stream[NoData]）与 `popRsp: Flow(T)`（响应，无反压）。popCmd 在占用数为 0 的当拍拉低 ready；每次 popCmd fire 使占用数减 1，并在 fire 后第 `readLatency` 拍产生一次 popRsp.valid，交付该 cmd fire 拍栈顶元素。popRsp 按 cmd fire 顺序一一对应交付，下游 MUST 每拍可接收。

#### Scenario: 基本 LIFO 顺序

- **WHEN** 依次压入 A、B、C 后连续发出 3 次 popCmd
- **THEN** popRsp 按 C、B、A 顺序交付，每次 rsp 与对应 cmd 相隔 readLatency 拍

#### Scenario: 空栈命令反压

- **WHEN** 占用数为 0 且 popCmd.valid 拉高
- **THEN** popCmd.ready 当拍为低，不产生读操作，后续无虚假 popRsp

#### Scenario: 响应延迟计数

- **WHEN** popCmd 在 t0 fire
- **THEN** 对应 popRsp.valid 恰在 t0+readLatency 拍拉高（墙钟拍，t0 为读使能拍）

### Requirement: 在途 pop 数据不受后续 push 影响

popCmd fire 即该次 pop 的线性化点；其 rsp 数据 MUST 为 cmd fire 拍的栈顶值。cmd 之后、rsp 交付之前发生的任何 push（含写入同一物理地址的槽复用）不得改变该 rsp 数据，也不得造成元素丢失或重复。

#### Scenario: 延迟窗口内 push 同地址（pop 先 push 后）

- **WHEN** t0 popCmd 弹出栈顶 X，t0<k<t0+readLatency 期间 push Y 复用 X 的物理地址
- **THEN** t0+readLatency 的 rsp 交付 X；Y 成为新栈顶，由后续 popCmd 弹出

#### Scenario: push 先 pop 后读到新值

- **WHEN** t0 push Y，t0+1 popCmd fire
- **THEN** 该次 rsp 交付 Y（读采样时新值已写入）

#### Scenario: 多在途 pop 穿插 push

- **WHEN** 连续多次 popCmd 在途期间穿插 push
- **THEN** 各 rsp 仍按各自 cmd fire 拍的栈顶值交付，无丢失、无重复、无串值

### Requirement: 同拍 push 与 popCmd

占用数介于 1 与 depth-1 之间时，push 与 popCmd SHALL 允许同拍 fire；该拍弹出旧栈顶、压入元素复用被弹槽成为新栈顶，占用数净变化为 0。

#### Scenario: 占用为 1 时同拍收发

- **WHEN** 栈内仅 1 个元素 A，同拍 push B 与 popCmd 均 fire
- **THEN** 对应 rsp 交付 A，B 成为新栈顶，occupancy 保持 1

#### Scenario: 中间水位同拍收发

- **WHEN** 占用数在 2 到 depth-1 之间，同拍 push 与 popCmd 均 fire
- **THEN** rsp 交付旧栈顶，新压入元素成为下一次 pop 的数据，occupancy 不变

### Requirement: 稳态吞吐

占用充足时 popCmd SHALL 支持每拍 1 次 fire，popRsp 在 readLatency 拍延迟后以每拍 1 次的速率连续交付；push 亦支持每拍 1 次 fire；两者可同拍并行。

#### Scenario: 连续弹出无气泡

- **WHEN** 预先压入不少于 readLatency+2 个元素，随后每拍发 popCmd
- **THEN** 每拍 popCmd fire，自首个 rsp 起每拍 popRsp.valid，直至栈内元素耗尽

#### Scenario: 同拍收发稳态

- **WHEN** 占用维持在 1 到 depth-1 之间，每拍 push 与 popCmd 同拍 fire
- **THEN** 两侧均每拍 fire，rsp 流水连续，occupancy 恒定

### Requirement: 占用数指示与复位

`occupancy` SHALL 等于累计 push fire 数减累计 popCmd fire 数，随 fire 逐拍更新。复位后模块 MUST 处于空栈状态：occupancy 为 0，无虚假 popRsp，不产生读操作。

#### Scenario: 复位后状态

- **WHEN** 复位释放
- **THEN** occupancy 为 0，popCmd.ready 为低，push.ready 为高，popRsp.valid 为低

#### Scenario: 占用数跟踪

- **WHEN** 任意 push/popCmd fire 序列（含同拍收发）
- **THEN** 每拍 occupancy 等于历史 push fire 总数减 popCmd fire 总数

### Requirement: 参数合法域

配置 MUST 满足：`readLatency >= 2`；`depth` 为 2 的幂且不小于 2。非法参数 SHALL 在 RTL 生成期（elaboration）报错拒绝。

#### Scenario: 非法读延迟被拒绝

- **WHEN** 以 readLatency = 1 实例化并生成 RTL
- **THEN** 生成期 require 失败，不产出 RTL

#### Scenario: 长时间回绕运行

- **WHEN** 以合法参数运行累计超过 depth 次的随机 push/popCmd 混合流
- **THEN** rsp 序列始终满足严格 LIFO 与在途数据不变性，occupancy 始终准确