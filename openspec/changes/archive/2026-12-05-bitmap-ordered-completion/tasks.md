# Tasks

> 执行进度原记于 SDD ledger（.superpowers/sdd/2026-12-02-bitmap-de|dv/progress.md），归档时对齐勾选。
> 部分任务按用户 review 裁定演进交付（详见 design.md D6/D8/D9 与 ledger Ruling）：命中判定用 *_addr 寄存器（非 anticipate next）；dump 统一 RAM0 读+流水按序（去串行化）；init/clr 复用 scan_ptr；clr_full 契约内不可达保留作防御（DV 实测峰值=2）；DV 后端 Icarus（X 态需求，Task 0 硬门禁实证）。

## 1. 骨架与参数

- [x] 1.1 重写 `BitMap` 参数与 `io` Bundle：`bitmapNum/ramDataWidth/dualRamEn/dumpEn`，接口 `cmpl` Flow、`avail` Stream、`release` Flow、`dump`（条件）Stream→Flow、`init_done` Bool；`require(isPow2(ramDataWidth))`、`require(bitmapNum%ramDataWidth==0)`、`require(bitmapNum>=2*ramDataWidth)`。验证：`sbt compile` 通过，非法参数（含 depth<2）elaboration require 失败。
- [x] 1.2 按 `dualRamEn` 例化一份或两份 `MemWriteFirst(Bits(ramDataWidth), bitmapNum/ramDataWidth, 3)`，`noIoPrefix()`。验证：生成 Verilog 含对应数量 RAM，`sbt "runMain libext.bitmap.BitMapApp"` 成功。

## 2. 扫描与轮换

- [x] 2.1 实现 `bit_index` 头阻塞扫描与 `avail` 输出（valid=当前 bit，fire 才前进），末级输出级 pipeline 按 Flow 类型处理（avail 接口仍 Stream）。验证：仿真断言输出严格递增、空洞处停等。
- [x] 2.2 实现 primary/backup 地址交替递增与轮换（末 bit fire 同拍切地址+发起 fetch），fetch 读回 OR 装载；轮换当拍命中判定 anticipate 下一地址且 buffer 装载保留该 cmpl（不被 clearAll 覆盖）；首轮不发起初始 fetch。验证：仿真断言整 entry 输出完才切换、fetch 窗口及轮换当拍 cmpl 不丢、首轮 entry0/1 由命中装载。

## 3. cmpl 命中与 RAM RMW

- [x] 3.1 实现命中判定（只比 entry 地址）：命中置 buffer bit，非命中生成 `cmpl_event` 读请求。验证：仿真覆盖命中/非命中两路径置位正确。
- [x] 3.2 实现读回 RMW 写回（`cmpl_index_oh | rdata`，Delay 对齐 readLatency=3）。验证：仿真断言非命中完成经 RAM 置位并最终输出一次。

## 4. 单 RAM 模式

- [x] 4.1 单 RAM fetch 读回装 buffer + 整 entry 写 0；读仲裁优先级 `cmpl(miss) > primary > backup > dump`。验证：仿真断言 fetch 后 RAM entry 为 0。
- [x] 4.2 单 RAM release 在轮换拍发出（记上一 entry），payload 恒 `ramDataWidth`，不内部打拍；release 无反压、外部恒接收。验证：仿真断言 release 顺序与 avail entry 顺序一致、计数恒 W、外部恒接收不丢信用。

## 5. 双 RAM 清理引擎

- [x] 5.1 读口分工：RAM0 仅 primary/backup fetch（读回不写，两源经 lowerFirst 仲裁汇聚）；RAM1 仲裁 `cmpl(miss) > clear > dump`。验证：仿真/波形确认 fetch 走 RAM0、其余走 RAM1、RAM0 双源仲裁串行。
- [x] 5.2 实现 `clr_pending`（轮换+1/清理读 fire-1）与 `clr_ptr` mod N，清理读回 Delay3 写 0 镜像两份 RAM，写 0 同拍 release=W。验证：仿真断言按消耗顺序清理、release 计数恒 W。
- [x] 5.3 实现 `clr_pending` 上限（N-1 可配）反压轮换。验证：cmpl 突发压力仿真断言不重复 fetch、pending 不超上限。
- [x] 5.4 写端口 mux（cmpl 写/clear 写源自 RAM1 串行读回，无写仲裁）。验证：波形确认两写源不同拍、镜像写一致。

## 6. dump 查询

- [x] 6.1 `dumpEn` 条件生成端口；查询统一串行化（一次一个），命中 buffer 旁路、fetch-pending 改走 RAM 读、miss 走 RAM 读最低优先级，输出 Flow(Bool) 与查询严格同序。验证：仿真覆盖命中/非命中/fetch-pending 三态返回值正确、连续混合查询输出同序；`dumpEn=false` 无该端口。

## 7. 上电初始化

- [x] 7.1 init 先读后写 0 全部 entry，完成拉 `init_done`；单 RAM init 读并入仲裁，双 RAM 复用 RAM1 清理读口（强制 clr_pending=N，init 期豁免 N-1 反压上限，完成后恢复）。验证：仿真断言 init 后全 RAM 为 0、`init_done` 时序正确、init 期间不接收 cmpl/dump。

## 8. 生成入口与调用点迁移

- [x] 8.1 更新 `BitMapApp` 为新参数/接口，新增双 RAM/dump 变体生成入口；DE/DV 均用 SpinalConfig 三件套 `nameWhenByFile=false, genLineComments=true, mergeSyncProcess=false`（DV 侧 `SimConfig.withConfig`）。验证：`sbt "runMain libext.bitmap.BitMapApp"` 及变体生成成功，生成 RTL 带行尾映射注释。
- [x] 8.2 检索仓库 `new BitMap(` 调用点并迁移到新构造（BREAKING）。验证：`sbt compile` 全仓通过，无旧双参调用残留。

## 9. 集成回归

- [x] 9.1 乱序压力 + release-before-reissue 流控配对回归（单/双 RAM × dump 开关组合）：外部按 release 复用指针， scoreboard 校验每完成恰好输出一次、release 累计等于完成总数。仿真遵守工程约定：Verilator FST 逐 testcase 进程隔离（规避 SIGSEGV）、scoreboard 终检 `checkEmptyness`、仿真线程禁读 signalCache。验证：全部组合仿真通过。
- [x] 9.2 违约负例：外部提前复用（不待 release）时检测丢 bit/重复输出，确认模块行为与 spec 契约边界一致。验证：负例仿真按预期暴露违约后果。