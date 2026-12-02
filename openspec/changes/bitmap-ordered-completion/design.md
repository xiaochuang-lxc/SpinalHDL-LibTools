# Design

## Context

见 proposal.md（Why）。现状约束：依赖 `libext.memext.MemWriteFirst`（`readLatency>2`，本设计取 3；内部已处理读写同拍/写滞后读的 WriteFirst bypass，`rcmd`/`rdata` 均为 Flow）。参考实现 `BitMap.scala` 已具备 ping-pang + 读仲裁 + 读回 RMW 骨架，本设计在其上扩展接口与双 RAM/清理/release/dump/init，并修正扫描与复用语义。

## Goals / Non-Goals

**Goals:**
- 指针乱序进、严格按序出，每个完成恰好输出一次。
- 单/双 RAM 可配，统一 release-before-reissue 复用契约。
- 双 RAM 清理引擎有界、可证不重复 fetch。

**Non-Goals:**
- 不做指针发放/事务管理（外部职责）。
- 不处理 init 期间 cmpl/dump 的内部缓冲（外部 init_done 门控）。
- 不支持非整除位宽（require 整数倍）。
- 不做跨时钟域（单时钟）。

## Decisions

### D1: 严格头阻塞按序扫描，而非跳洞扫描
`bit_index` 指向下一个待输出指针，仅在该 bit 为 1 且 `avail` fire 时前进；为 0 则停等。整 entry 全部输出后才轮换。
- 理由：保证输出递增且与 release 顺序可配对；使"已输出前缀"明确，配合流控排除晚到命中。
- 备选：跳洞扫描 + 重排——会破坏顺序契约且需额外重排缓冲，否决。

### D2: 命中判定只比 entry 地址（不加 index 比较）
在 release-before-reissue 契约下，一个 entry 的一次承接期内每 bit 至多一次 cmpl，且必发生在该 bit 输出之前，故"地址命中但 index 已扫过"不可达。
- 理由：省比较器；契约把晚到命中排除在可达状态之外。
- 备选：加 `index >= bit_index` 比较、晚到走 RAM RMW——单 RAM 无 release 时曾考虑，但统一引入 release 后不再需要；双 RAM 下晚到走 RAM 反而会与未清旧 bit 混淆，否决。

### D3: 单 RAM 也引入 release，轮换拍发出（记上一个 burst）
单 RAM fetch 读回即装 buffer + 整 entry 写 0；release 在该 buffer 轮换拍发出，对应刚输出完的上一 entry（其 RAM 早已在自身 fetch 时清 0）。
- 理由：使"已清 0 + 已消费"两复用前提同时满足，与双 RAM 契约统一；若在 fetch 读回拍发 release 会过早（旧完成尚未输出），外部重发将撞进同轮 residency，否决。
- 备选：单 RAM 无 release、约定轮换后才复用——可行但契约不统一，否决。

### D4: release 计数恒为 ramDataWidth（常数，不 popcount）
整 entry 必全部按序输出后才清理/轮换，故计数恒 W。
- 关键理由：双 RAM fetch 不写回，residency 期间命中 cmpl 只置 buffer 不写 RAM，清理时 RAM 仅含 fetch 前子集，`popcount(RAM)` 会少计 residency 完成 → 外部卡死。常数 W 覆盖含 buffer-only 的全部完成。
- 备选：popcount(RAM)——少计，否决；popcount(buffer)——轮换时已清，需提前捕获，等价常数 W，取常数最简。

### D5: 双 RAM 清理引擎 = 信用计数 + clr_ptr，先读后写 0
- `clr_pending`：轮换拍 +1（primary/backup 各一），清理读 fire -1。drained 顺序天然等于扫描顺序，故无需存地址，`clr_ptr` mod N 复现。
- 清理读 `clr_read`（Stream）进 RAM1 仲裁，优先级 `cmpl(miss) > clear > dump`；读回 Delay 3 拍后写 0，镜像两份 RAM，写 0 同拍发 release=W。
- 读这一步把 clear 纳入 RAM1 读仲裁域，与 cmpl 读串行化 → 写回按读序落盘，避免复活竞争。
- 理由：有界、顺序自洽、写端口天然不撞拍。
- 备选：drained 地址 FIFO——等价但多存地址，否决；盲写 0 不读——脱离仲裁域有写序风险，否决。

### D6: 清理追上约束（clr_pending 上限反压）
`clr_pending` 上限设 `N-1`（可配），达上限反压轮换（stall avail 末拍 fire）。保证清理落后扫描不足一轮，下一轮 fetch 不会读到未清旧 bit。
- 理由：双 RAM fetch 不写 0 的硬约束，需防清理落后≥一轮致 fetch 读未清旧 bit。
- **clr_full 契约内不可达（纠正分析）**：clr 读 RAM1，**只有 miss cmpl（非 resident）占 RAM1 饿死 clr；hit cmpl（resident）只置 buffer 不读 RAM**，反而给 clr 让出空隙。而轮换由 resident 排空驱动：初始 resident（0/1）靠 hit cmpl 排空（clr 得以 fire），后续 entry 靠 miss cmpl 预装载后排空走 avail 输出（不占 RAM1）。首轮 miss 突发有限（(depth-2)×W）且其后 clr 自由；稳态 miss cmpl 受 release（=clear）门控自调节（clr 饿死→无 release→无重发→miss 停→clr fire）。任意乱序下 clr_pending ≤ depth-2，clr_full（===depth-1）不可达。（先前“首轮 cmpl 突发饿死 clr 可达 clr_full”举例有误——误把 hit cmpl 当作占 RAM1，作废。）
- **保留 clr_full 作契约违例防御**：契约内为死逻辑，但外部不遵 release-before-reissue 猛发 miss cmpl 时可兜底；廉价（1 比较器+AND）。**待 DV 乱序+批量重发实测 clr_pending 峰值后再议是否移除**。
- **单 RAM 无需 clr_full**：单 RAM fetch 读后立即写 0（fetch 即清），entry 被取时原子清零，无独立清理 backlog，故 `stall_clear = if(dualRamEn) clr_full else False`。
- **avail 显式门控 init_done（两模式）**：`avail_tmp.valid := io.init_done && buffer位 && !stall_clear`。init 未完不输出（不依赖外部 cmpl 门控的隐式保证，更稳健）。stall_clear 不再乘 init_done：init 期无轮换→clr_pending=0→clr_full 恒 False，该项冗余。
- 备选：无上限靠优先级——契约内 clr_pending 本就不越界，但失去契约违例保护；取保留上限兜底。

### D7: 写端口无需仲裁
cmpl 写与 clear 写均源自 RAM1 串行读回（同 latency=3），不可能同拍有效，mux 选择即可；RAM0 写口接同一套镜像写，其读口仅 fetch，冲突由 WriteFirst bypass 处理。

### D8: fetch 窗口 OR 装载 + 地址命中（时序优化）
命中判定只比当前 entry 地址寄存器 `primary_addr`/`backup_addr`（不用 next_addr 组合 mux，避免 cmpl→hit→arbiter 路径多一级逻辑、时序恶化）。轮换拍 buffer 清 0；fetch 读回 OR 装载。
- **轮换当拍 incoming cmpl**：地址寄存器尚为旧值，cmpl 到 incoming 判 miss 走 RAM RMW。因 fetch valid 为寄存器（轮换 T 置位、T+1 才 fire），cmpl（组合 valid，T fire）读先于 fetch 读一拍；cmpl 写@T+3 = fetch 读(T+1)+2，被 MemWriteFirst bypass（覆盖 +0/+1/+2，源码核实）送入 fetch rdata → buffer 本轮拿到该 bit。双 RAM 镜像写同源，RAM0 fetch 读同样 bypass 掉 T+3 镜像写，行为与单 RAM 一致。
- 理由：正确性由 WriteFirst bypass + fetch 寄存 valid 保证；命中用寄存器输出缩短组合路径。
- 约束：依赖 readLatency=3（bypass 覆盖 +2）与 cmpl>fetch 优先级；若改 readLatency 或优先级需重核。
- **depth=2 边界**：incoming 地址回绕等于旧地址寄存器，轮换拍 cmpl 判 hit；故轮换拍装载保留命中位（`(cmpl.valid && hit) ? oh | 0`）防丢。depth≥3 轮换拍命中旧地址属契约外，该条件自然清 0。保留逻辑在 buffer 装载 mux，不在 cmpl→arbiter 关键路径。
- 备选：next_addr anticipate（命中直接进 buffer，不依赖 bypass）——正确但多一级组合逻辑、时序较差，否决。

### D9: dump 直接参与 RAM0 读仲裁 + 读回 OR buffer（流水按序）
dump 指令译码（ptr→entry addr）后**直接参与 RAM0 读仲裁**（最低优先级，与 fetch 共口；双 RAM 两份镜像同数据，统一单/双 rdata 源为 ram0），**不做 outstanding 串行化**。统一 3 拍 RAM 读延迟，读回按 fire 序返回→无 tag 的 Flow(Bool) 天然与查询同序。读回拍 `dumpRsp = ram0.rdata[index_d] | buffer位(若 addr_d 仍命中当前 p/b)`。
- **无旁路/inflight/串行化状态机**：永远读 RAM（有内容）不会旁路到 fetch 窗口空 buffer 返回假 0；residency 位（cmpl 命中只置 buffer 不写 RAM）由读回 OR buffer 捕获。dump_busy/dump_rd_pending/dump_addr_cap/index_cap 全删——dump_fire 经 Delay(3) 标 dumpRsp.valid，dump_addr/index 经 Delay(3) 对齐读回（移位链每拍采样，fire+3 自然持有 fire 拍值，无需显式锁存）。
- **正确性**：resident entry RAM 位 ⊆ buffer 位（fetch 已装载），OR 幂等=buffer 值；miss entry buffer 位=0→ram 位；fetch 窗口读 RAM OR buffer 累积位无假 0。流水多笔在途，各读回 Delay 对齐各自 fire 拍 addr/index，按序配对。
- **演进教训**：outstanding=1 串行化原是 bypass 时代为消除“旁路 1 拍 vs RAM 读 3 拍”延迟混序而设；统一 RAM 读后延迟一致、流水天然按序，串行化理由消失→其 busy/pending/cap 状态机为遗留过度设计，应随 bypass 删除一并移除。
- 代价：dump 延迟恒 3 拍+仲裁等待（无旁路 1 拍快路径）；与 fetch 共 RAM0 读口（观测类可接受）。`dumpEn=false` 不生成端口。

### D10: init 独立扫描引擎（实现回写）
上电先读后写 0 全部 entry，完成拉 init_done。采用独立 init 扫描引擎：`init_addr` 遍历 0..depth-1，`init_read` 并入读仲裁（单 RAM 接 ram0、双 RAM 接 ram1，优先级最高），读回写 0；`init_done` 在末次写 0 完成后经寄存器置位（不依赖 WriteFirst bypass）。init 期间 cmpl/dump 外部 init_done 门控。
- 偏差说明：原拟「双 RAM 复用清理读口、强制 clr_pending=N」，实现改为独立 init 引擎并入 RAM1 读仲裁——行为与 spec 等价（init 走 RAM1 读口、先读后写 0），且避免 clr_pending 多驱动冲突。clr_pending 仅计正常轮换，init 期恒 0。

### D11: 参数 depth≥2（G3）
追加 `require(bitmapNum >= 2*ramDataWidth)`（即 RAM depth≥2）。ping-pang 需两个 entry；depth=1 时 `backup_addr init 1` 越界、`log2Up(1)=0` 位宽退化。

### D12: release 无反压恒接收契约 + 不内部打拍（G4/G5）
release 为 Flow，**不接受反压**，外部 MUST 恒接收，否则丢信用致复用卡死。release 在轮换拍（单 RAM）/清理写 0 拍（双 RAM）发出，**不在内部额外打拍**，无需与 avail 末级流水对齐。
- 理由：轮换/清理已发生，外部据 release 重发的 cmpl 必 miss（entry 已不在 buffer），引脚上 release 早于 avail 末 bit 不影响正确性；按序配对仍成立。

### D13: 首轮无初始 fetch（G6）
上电 init 清 RAM 后**不发起初始 fetch**。primary_addr=0/backup_addr=1 自首拍即承接，entry0/1 由 cmpl 命中 buffer 装载，entry2+ 才靠轮换 fetch。无需为首轮额外装载逻辑。

### D14: RAM0 fetch 双源仲裁（G9）
双 RAM 的 primary/backup 两个 fetch 读共享 RAM0 读口，经仲裁汇聚，可采用 `lowerFirst`。RAM1 仲裁优先级仍 `cmpl(miss) > clear > dump`。

### D15: 输出级 pipeline 为 Flow 类型（G8）
此处 pipeline 为 Flow 类型，Stream 双向「s2m 先于 m2s」顺序约定不适用于该 Flow 级；avail 接口仍为 Stream（保留外部 ready 反压）。

### D16: SpinalConfig 三件套 DE/DV 一致（G7）
RTL 生成与仿真均须 `nameWhenByFile=false, genLineComments=true, mergeSyncProcess=false`：DE 侧 `SpinalConfig(...)`，DV 侧 `SimConfig.withConfig(同配置)`。承载 RTL↔Scala 映射与波形调试定位。

### D17: init 与清理上限互不干扰（实现回写）
init 采用独立扫描引擎，clr_pending 在 init 期恒 0（无轮换），正常上限 N-1 反压天然不受 init 影响；`clr_full` 反压项 gate 以 `io.init_done` 确保仅正常态生效。无需「init 期强制 clr_pending=N 豁免上限」。

## Risks / Trade-offs

- [外部违反 release-before-reissue 契约] → 晚到命中/未清窗口 cmpl 可达，致丢 bit 或重复输出。Mitigation：spec 明确 MUST 契约；仿真加违约负例检测；文档警示。
- [双 RAM 清理被 cmpl 突发饿死] → clr_pending 触顶反压 avail，吞吐下降。Mitigation：clear 优先级高于 dump；上限可配；压力仿真验证不重复 fetch。
- [头阻塞 HOL：某指针长期不完成] → avail 永久停等。Mitigation：属完成集合有限的前提下的固有行为，由外部保证最终完成；非模块缺陷。
- [avail 末级 pipelined 引入延迟] → release/avail 顺序配对需计及流水延迟。Mitigation：release 与 avail 同序发出，外部按序配对即可，延迟不影响顺序。

## Migration Plan

1. 重写 `BitMap.scala`，保留包路径与模块名；更新 `BitMapApp` 参数/接口。
2. 旧双参构造与旧 io 为 BREAKING：检索仓库内 `new BitMap(` 调用点并迁移到新参数/接口。
3. 新增单/双 RAM、dump、init、release 流控、乱序压力仿真；回归通过后归档 change。
4. 回滚：保留旧实现于 git 历史，必要时 revert 本次重写。