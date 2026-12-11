# Proposal

## Why

现有 `libext.bitmap.BitMap` 仅支持单 RAM、固定整除位宽、无 release/dump/init 接口，且命中判定只比地址，在乱序完成返回场景下存在晚到 bit 丢失与重复输出风险。需要一个以 RAM + ping-pang buffer 为核心、可选双 RAM、带 release 流控与 dump 查询的完成位图模块，保证指针乱序进入、按序输出，并对外提供可复用指针的清零信用。

## What Changes

- 重写 `BitMap` 模块（保留 `libext.bitmap` 包路径与模块名），接口扩展为：`cmpl`（Flow 指针）、`avail`（Stream 按序指针）、`release`（Flow 清零 bit 数）、`dump`（Stream 查询地址 → Flow 0/1）、`init_done`（单比特）。
- 参数扩展：`bitmapNum`（须为 `ramDataWidth` 整数倍）、`ramDataWidth`（2 的 N 次方）、`dualRamEn`、`dumpEn`。
- 核心结构：WriteFirst RAM（深度 `bitmapNum/ramDataWidth`）+ primary/backup 两个寄存器 buffer，地址交替递增；avail 严格头阻塞按序输出，整 entry 输出完即轮换。
- 单 RAM：fetch 读回装 buffer 并整 entry 写 0；release 在轮换拍发出（记上一个 burst）；读优先级 `cmpl(miss) > primary > backup > dump`。
- 双 RAM：两份 RAM 镜像写；RAM0 承接 primary/backup fetch 读（不写回），RAM1 承接 `cmpl(miss) > clear > dump` 读；独立清理引擎按消耗信用先读后写 0，写 0 同拍发 release；release 计数恒为 `ramDataWidth`。
- 统一复用契约：外部仅在 release 报告某 entry 清零后才可重新发放该 entry 内指针；由此晚到命中不可达，命中判定只比地址。
- init 采用先读后写清 0 全部 entry，完成后拉 `init_done`；init 期间 cmpl/dump 由外部 `init_done` 门控。
- **BREAKING**：移除旧 `BitMap(bitmapNum, ramDataWidth)` 双参构造与旧 `io` 定义；旧 `BitMapApp` 生成入口需更新。

## Capabilities

### New Capabilities
- `bitmap-completion-reorder`: 完成指针乱序接收、按序输出、RAM+ping-pang 缓冲、release 清零信用流控、dump 状态查询与 init 初始化的位图重排行为。

### Modified Capabilities
<!-- 无现有 specs，不涉及修改 -->

## Impact

- 代码：`src/main/scala/libext/bitmap/BitMap.scala`（重写）；依赖 `libext.memext.MemWriteFirst`（readLatency>2，内部 WriteFirst bypass）。
- 测试：新增/更新 `src/test/scala/libext` 下 BitMap 仿真（单/双 RAM、dump、init、release 流控、乱序压力）。
- 生成入口：`BitMapApp` 更新参数与接口；可能新增双 RAM/dump 变体生成入口。
- 对外契约：使用方须遵守 release-before-reissue 流控；init 期间须门控 cmpl/dump。