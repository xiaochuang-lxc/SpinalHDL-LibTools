# Proposal

## Why

工程缺少 RAM Backing 的 LIFO（栈）流式模块：寄存器阵列实现在大容量下面积不可接受，而裸 RAM 的读延迟（block RAM ≥2 拍）需要被接口语义正确吸收。经探索裁决（2026-12-11），放弃"栈顶缓存+预取队列"方案（复杂度高：队列/tag/信用/发射松弛），采用 **read-on-pop 命令/响应式**：pop 拆为 cmd（Stream 握手）与 rsp（Flow 无反压）两通道，读延迟暴露在 rsp 延迟上而非握手路径上，以 readFirst 采样语义保证严格 LIFO。补齐 libext 流式存储构件（FIFO 已有 MultiChannelFifo，LIFO 空缺）。

## What Changes

- 新增 `libext.fifo.StreamLifo` 组件，单时钟域：
  - `push: slave Stream(T)`，仅受满反压
  - `popCmd: slave Stream(Bool)`（payload 无用，仅握手），空栈反压
  - `popRsp: master Flow(T)`，无反压，cmd fire 后 N 拍交付数据
  - `occupancy` 输出（= sp，cmd fire 即减）
- 语义：pop 线性化点 = cmd fire；rsp 交付 cmd 拍采样的栈顶旧值；t0~tN 窗口内的 push 不影响在途 pop 数据（严格 LIFO，线性化论证见 design）
- RAM 策略：`Mem.readSync(sp-1, en, readUnderWrite = readFirst)`（已源码核实 1.11.0 发射行为），同拍 push+pop 复用 sp-1 槽时保证返回旧值；**明确不引入 WriteFirst 旁路**（memext 家族解决的是"同一逻辑 entry 更新"，本设计是"同物理地址不同逻辑元素"，旁路会破坏 LIFO 序并丢数据）
- 参数：`readLatency ≥ 2`、`depth` 2 幂 ≥2；无 queueDepth（队列已废弃）
- 配套设计文档 `doc/design/StreamLifo.md` 重写落盘；DV 验证另列任务（spinal-dv）
- **BREAKING**（相对本 change 前一版工件）：pop 单 Stream 接口改为 cmd/rsp 双通道；committed 语义锚点从"valid 呈现"改为"cmd fire"；queueDepth 参数移除

## Capabilities

### New Capabilities

- `ram-lifo`: RAM 背书的命令/响应式 LIFO 存储能力——push Stream 接收、popCmd/popRsp 握手与延迟契约、在途 pop 数据不受后续 push 影响的严格 LIFO 序、稳态吞吐、同拍收发与参数合法域

### Modified Capabilities

（无——现有 `bitmap-completion-reorder` 的需求不受影响）

## Impact

- 新增 main 源码：`src/main/scala/libext/fifo/StreamLifo.scala`；裸 `Mem.readSync(readFirst)` + `Delay` 链，**零 memext 依赖**
- 新增 test 镜像目录（SimEnv/Test，spinal-dv 范式）；`doc/design/StreamLifo.md` 重写
- 下游消费者契约：popRsp 为 Flow，必须每拍可收（无反压能力）
- 不影响现有模块；遵循工程 SpinalConfig 三件套与编码约定