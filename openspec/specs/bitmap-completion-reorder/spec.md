# bitmap-completion-reorder Specification

## Purpose

提供完成指针的乱序接收与严格按序输出能力，以 RAM + ping-pang 缓冲承载位图状态，并通过 release 清零信用对外实施指针复用流控，附带 dump 状态查询与上电初始化。

## Requirements

### Requirement: 完成指针乱序接收
模块 SHALL 通过 `cmpl`（Flow，payload 为指针）接收任意顺序的完成指针，并据此置位对应位图 bit。指针取值 MUST 小于 `bitmapNum`。当指针所在 entry 当前由 primary/backup buffer 承接时，SHALL 直接更新 buffer 对应 bit；否则 SHALL 以先读后写方式更新 RAM 对应 bit。

#### Scenario: 乱序完成置位
- **WHEN** 以任意顺序经 `cmpl` 送入一批合法指针
- **THEN** 每个指针对应的位图 bit 被置 1，且每个完成最终经 `avail` 恰好输出一次

#### Scenario: 命中缓冲直接更新
- **WHEN** `cmpl` 指针所在 entry 正由 primary 或 backup buffer 承接
- **THEN** 该 bit 在 buffer 中置位，不发起 RAM 读

### Requirement: 指针严格按序输出
模块 SHALL 通过 `avail`（Stream，payload 为指针）按指针递增顺序输出已完成指针。输出 SHALL 头阻塞：在下一个待输出指针的 bit 置 1 之前不得越过它输出后续指针。

#### Scenario: 空洞处停等
- **WHEN** 下一个待输出指针尚未完成（bit 为 0），而其后指针已完成
- **THEN** `avail` 停在该指针处不前进，直到其完成后才输出并继续

#### Scenario: 按序无重复
- **WHEN** 一批指针乱序完成
- **THEN** `avail` 以递增顺序输出每个已完成指针恰好一次，不重复、不跳序

### Requirement: 缓冲轮换
primary/backup buffer SHALL 在各自当前 entry 的全部指针均已输出后，于最后一个指针输出的同拍切换到下一地址并发起 RAM fetch。两 buffer 地址交替递增，乒乓接续输出。

#### Scenario: 整 entry 输出完即切换
- **WHEN** 某 buffer 当前 entry 的最后一个指针经 `avail` 输出
- **THEN** 该 buffer 同拍切换到下一地址并发起 fetch，不等 fetch 返回

#### Scenario: fetch 窗口内完成不丢失
- **WHEN** 切换后 fetch 读尚未返回期间，`cmpl` 命中新地址
- **THEN** 该 bit 先置入 buffer，fetch 读回以 OR 方式装载，窗口内置位被保留

#### Scenario: 轮换当拍 incoming 完成不丢
- **WHEN** 某 buffer 轮换当拍，`cmpl` 指向即将承接的 incoming 地址
- **THEN** depth≥3 时地址寄存器尚为旧值判 miss，走 RAM RMW 经 fetch+2 bypass 回 buffer；depth=2 时 incoming 回绕等于旧地址判 hit，轮换拍装载保留该命中位；两种情形该 bit 均本轮装入 buffer 按序输出，不丢、不死锁

#### Scenario: 首轮无初始 fetch
- **WHEN** 上电 init 完成后进入首轮
- **THEN** 不发起初始 fetch，entry0/1 由 `cmpl` 命中 buffer 装载，entry2+ 靠轮换 fetch

### Requirement: release 清零信用与复用流控
模块 SHALL 通过 `release`（Flow，payload 为本次清零的 bit 数）对外报告 entry 清零。每个 entry 的 release 计数 SHALL 等于 `ramDataWidth`。release 不接受反压，外部 MUST 恒接收；release SHALL 在轮换拍（单 RAM）/清理写 0 拍（双 RAM）发出，不在内部额外打拍。外部 MUST 仅在收到某 entry 的 release 后才可重新发放该 entry 内的指针，且 MUST 寄存接收 release（重发 cmpl 最早于 release 次拍，禁止 release→cmpl 同拍组合回环）；模块在该契约下保证命中判定只需比较 entry 地址。

#### Scenario: 单 RAM 轮换发 release
- **WHEN** 单 RAM 模式下某 buffer 轮换（其上一 entry 已输出完且 RAM 已在 fetch 时清 0）
- **THEN** 同拍经 `release` 发出计数 `ramDataWidth`，对应该上一 entry

#### Scenario: 双 RAM 清理发 release
- **WHEN** 双 RAM 模式下清理引擎对某已消费 entry 写 0
- **THEN** 写 0 同拍经 `release` 发出计数 `ramDataWidth`

#### Scenario: 契约排除晚到命中
- **WHEN** 外部遵守 release 后才复用的契约
- **THEN** 任一 entry 的一次承接期内每个 bit 至多收到一次 `cmpl`，且发生在该 bit 输出之前，不存在已输出 bit 再次被置位的情形

#### Scenario: release 恒接收
- **WHEN** 模块发出 release
- **THEN** 外部 MUST 当拍接收（无反压），不得丢弃，否则复用信用丢失

### Requirement: 双 RAM 清理引擎
双 RAM 模式下，模块 SHALL 以独立清理引擎按 primary/backup 的消耗进度，对已消费 entry 先读后写 0；两份 RAM SHALL 镜像同一套写逻辑。清理 SHALL 保证在下一轮 fetch 同一 entry 之前完成，以避免重复输出。

#### Scenario: 按消耗顺序清理
- **WHEN** primary/backup 依次输出完 entry
- **THEN** 清理引擎以相同顺序对已消费 entry 先读后写 0

#### Scenario: 清理追上约束
- **WHEN** 已消费未清理的 entry 数达到上限（小于一轮 entry 总数）
- **THEN** 模块反压缓冲轮换，使清理始终落后扫描不足一轮

#### Scenario: 读端口分工
- **WHEN** 双 RAM 模式发起读
- **THEN** primary/backup fetch 读与 dump 读走 RAM0（fetch 读回不写，优先级 fetch > dump），`cmpl`(非命中)、清理、init 读走 RAM1（优先级 `cmpl` > 清理）；两份 RAM 镜像写

#### Scenario: RAM0 fetch 双源仲裁
- **WHEN** primary 与 backup 同时发起 fetch 读
- **THEN** 两源经仲裁（可 lowerFirst）汇聚到 RAM0 读口，串行发起

### Requirement: dump 状态查询
当 `dumpEn` 使能时，模块 SHALL 提供 `dump` 输入（Stream，payload 为待查询指针）与对应输出（Flow，payload 为该指针当前状态 0/1）。dump 指令 SHALL 译码后直接参与 RAM0 读仲裁（优先级最低），**统一 3 拍 RAM 读延迟使输出 Flow 天然与查询同序**（无需 outstanding 串行化）；读回拍输出 `RAM 数据 | buffer 位（若查询地址仍命中当前 primary/backup）`。`dumpEn` 关闭时 SHALL 不生成该端口。

#### Scenario: 命中缓冲读回 OR
- **WHEN** `dump` 查询指针所在 entry 正由 buffer 承接（residency 位由 cmpl 命中只置 buffer 不写 RAM）
- **THEN** 经 RAM0 读（该 entry RAM 位 ⊆ buffer 位，fetch 读回已装载）读回拍 OR 上 buffer 中该 bit 当前值返回（OR 幂等），不返回假 0

#### Scenario: 非命中读 RAM
- **WHEN** `dump` 查询指针不在 buffer 承接范围
- **THEN** 经 RAM0 读返回该 bit 状态（buffer 位为 0），读请求优先级低于 fetch

#### Scenario: 输出与查询同序
- **WHEN** 连续发起多个 `dump` 查询（含命中与非命中混合，流水多笔在途）
- **THEN** 统一 RAM 读延迟，读回按 fire 序返回，输出 Flow 与查询顺序一致，各读回 Delay 对齐各自 fire 拍 addr/index

### Requirement: 上电初始化
模块 SHALL 在上电时以先读后写方式将全部 RAM entry 清 0，完成后置位 `init_done`（单比特）。init 期间 `cmpl`/`dump` SHALL 由外部以 `init_done` 门控，模块内部不缓冲；`avail` SHALL 由内部 `init_done` 门控（init 未完不输出，两模式）。

#### Scenario: 初始化完成
- **WHEN** 上电后全部 entry 完成读+写 0
- **THEN** `init_done` 置 1，此后模块进入正常接收/输出

#### Scenario: 单双 RAM 初始化读口
- **WHEN** 执行 init
- **THEN** 单 RAM 将 init 读并入其读仲裁；双 RAM 复用 RAM1 清理读口

### Requirement: 参数约束
模块 SHALL 要求 `ramDataWidth` 为 2 的 N 次方，`bitmapNum` 为 `ramDataWidth` 的整数倍且 `bitmapNum >= 2*ramDataWidth`（RAM depth≥2）；RAM 深度 SHALL 为 `bitmapNum/ramDataWidth`。`dualRamEn` 决定使用一份或两份 RAM，`dumpEn` 决定 dump 端口是否生成。

#### Scenario: 非法参数拒绝
- **WHEN** `ramDataWidth` 非 2 的幂、`bitmapNum` 非其整数倍、或 `bitmapNum < 2*ramDataWidth`
- **THEN** 在 SpinalHDL elaboration 阶段 require 失败

#### Scenario: 整 entry 计数
- **WHEN** 任一 entry 被消费/清理
- **THEN** 其有效 bit 数恒为 `ramDataWidth`，release 计数相应恒为 `ramDataWidth`