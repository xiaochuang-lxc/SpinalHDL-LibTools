# StreamLifo 验证计划

> 规范驱动、可追溯、覆盖闭环（spinal-verif-plan §P1-P7）。
> **黑盒纪律（用户指令 2026-12-11）**：DV 不阅读 `src/main/scala/libext/fifo/StreamLifo.scala` 源码；接口契约来自设计文档与 spec；构造签名已经编译器反馈核实（A-DV1 已闭环）。
> **栈迁移（2026-12-11 仓库升级，见 doc/run_archive/20261211_repo_vsc-stack-smoke.md）**：Scala 2.13.16 / SpinalHDL 1.15.0 / scalatest 3.2.19 + SpinalHDL-TB 子模块（dev@0b135ce），vsc 可用。
> 状态：计划定稿（搭平台前落盘）。追溯矩阵结果列初始一律 pending，凭运行归档回填。

## 0. 规范澄清与假设表

| # | 歧义/假设 | 原文/依据 | 采用假设 | 实证手段 | 裁决人 |
|---|-----------|-----------|----------|----------|--------|
| A-DV1 | DUT 构造/apply 签名文档未给出 Scala 形态 | 设计文档 §3「Config + Component + apply 工厂」、§6 参数表 | **已闭环（编译器反馈 2026-12-11）**：`StreamLifo(dataType: HardType[T], depth: Int, readLatency: Int)` apply 工厂，构造收 `StreamLifoConfig(...)`；DV 取 dataType=UInt(16 bits) | 编译通过（SimEnv 已按此实例化） | DE |
| A-DV2 | io bundle 成员名 | 设计文档 §2.1 端口清单 | `io.push` / `io.popCmd` / `io.popRsp` / `io.occupancy` | **已闭环（T-D0 首拍读数 2026-12-11：occ=3 与账本一致）** | DE |
| A-DV3 | popCmd（Event）监视方式 | 设计文档 §2.2「Event = Stream[NoData]」 | 用 `StreamMonitor`/valid&&ready 快照监视，不读 payload | 编译 + T-D0 | DV |
| A-DV4 | 延迟计数口径 | 设计文档 §2.3：cmd fire 拍 t0 → rsp.valid 拍 t0+N（墙钟拍） | 已裁决口径，checker 按采样沿计数精确比对 `rspCycle == cmdCycle + N` | T-D0/T-D4/T-C1 逐笔断言 | 用户（已裁决） |
| A-DV5 | DUT 形态 | 黑盒约束 | SimEnv 普通 class，已按 `extends StreamLifo(StreamLifoConfig(UInt(16 bits), depth, readLatency))` 编译通过 | 编译 | DV（已闭环） |
| A-DV8 | SKILL §14 时序语义核实版本为 1.11.0，本平台跑在 1.15.0 | spinal-tb-reference §T8 跨版本陷阱表 | **已闭环（1.15.0 源码核实 2026-12-11，sources 解压于 /tmp/spinalhdl-src-vXBAju）**：waitSampling/onSamplings 唤醒判据「沿前一致 + isSamplingEnable(=复位释放&&时钟使能)」不变（core sim/package.scala:954-968、1233-1251、isSamplingEnable 定义处）；Verilator 写直通不缓冲不变（SimVerilator.scala:112、VerilatorBackend.scala:808 `isBufferedWrite=false`）；`doSim(name, seed)` 存在（SimBootstraps.scala:589）。§14 结论全部沿用 | 源码核实；首轮 smoke 波形交叉验证仍做（经验佐证） | DV（已闭环） |
| A-DV6 | 复位形态 | 设计文档 §5 同步复位；forkStimulus 默认复位 16 周期 | 采样沿受复位门控，复位期 checker 挂起、模型清零 | **已闭环（T-D6 PASS + 波形 W2：复位前 cmd fire=1 而 rsp=0、复位后 stack_pointer 峰值 1）**；另需 finish 守恒按「自上次复位以来」增量核算（修复归档缺陷 3） | DV |
| A-DV7 | !valid 期间 payload 未定义（旧值或 X） | 设计文档 §8 已知限制 | checker **仅在 rsp.valid=1 拍读 payload** | **已闭环（T-O1 观测 2026-12-11：Icarus 下 valid=0 拍 payload 读得 0x90a1 随机值，与 §14.6 一致；行为已记录，待回填规范）** | DE（已成文） |

## 1. 范围与参考

**规范来源（版本锚点）**：
- `openspec/changes/ram-lifo/specs/ram-lifo/spec.md`（2026-12-11 方案 A 改写版，7 Requirement / 16 Scenario，下称 R1-R7 / S-Rxy）
- `doc/design/StreamLifo.md`（2026-12-11 架构定稿；契约 §2.3、约束 C1-C5、决策 D1-D6、假设 A1-A6）

**范围内**：单时钟域 push Stream / popCmd Event / popRsp Flow / occupancy；严格 LIFO 线性化（cmd fire 定格旧值）；同拍槽复用；满/空当拍反压；稳态 1/cycle；复位语义；参数合法域（depth 2 幂≥2、N≥2）；生成产物 readFirst 形态核对（A1 实证手段）。

**范围外**：popRsp 反压（Flow 契约下游恒收）、CDC、flush、多栈共享、FWFT 单 Stream pop、N=1、非 2 幂 depth（非法域仅做 elaboration 拒绝负测试）。

**环境**（2026-12-11 升级后）：Scala 2.13.16 / SpinalHDL 1.15.0 / scalatest 3.2.19（AnyFunSuite）/ Verilator 5.030（FST 逐例进程隔离）；iverilog 仅用于 T-O1 X 态观测。**SpinalHDL-TB 以 git submodule 引用**（third_party/SpinalHDL-TB，dev@0b135ce，§T1 标准配方），vsc 约束随机/覆盖率可用（升级验收冒烟 pass）。

## 2. 特性列表（§P2 类别清单逐类过）

| 类别 | 特性 | 规范来源 |
|------|------|----------|
| 数据通路 | F1 LIFO 保序与载荷完整性；F2 在途 pop 数据不变性（线性化旧值） | R2/R3 |
| 控制 FSM | N/A——无 FSM；以占用状态（empty/mid/full）×事件迁移替代（并入并发交互/接口协议） | 设计 §3 |
| 配置参数 | F3 参数角值（depth=2 最小、N=2/3/4）；F4 非法参数 elaboration 拒绝 | R7、设计 §6 |
| 接口协议 | F5 push Stream 满反压当拍语义；F6 popCmd Event 空反压当拍语义；F7 rsp Flow 固定 N 拍延迟、按序一一对应、无虚假 rsp | R1/R2 |
| 错误处理 | F8 满时 push 不被接收（不溢出）；F9 空时 cmd 不发读（无虚假 rsp/下溢） | R1/R2 |
| 复位 | F10 复位后空栈状态；F11 在途传输中途复位废弃在途、无虚假 rsp | R6、设计 §5 |
| 性能 | F12 稳态 cmd/rsp/push 各 1/cycle、同拍并行不互斥 | R5 |
| 并发交互 | F13 同拍 push+cmd 槽复用（旧值弹出、新值成顶、occ 净 0）；F14 边界双 valid 判定表（occ=0/full 时单侧 fire）；F15 多在途穿插 push | R3/R4、设计 §2.3 |
| CDC | N/A——单时钟域（设计 §5） | — |
| 观测项 | F16 !valid 期间 payload X/旧值（未定义行为，只观测）；F17 生成 Verilog readFirst 发射形态 | 设计 §8、§7 A1/§4.2 |

## 3. 测试点表（§P3 全字段）

| TP-ID | 描述（具体可测） | 特性 | 规范来源 | 优先级 | 检查方法 | 激励策略 | 覆盖项ID | 预期结果 |
|-------|------------------|------|----------|--------|----------|----------|----------|----------|
| TP-1.1 | occ<depth 时 push fire 被接收，次拍 occupancy+1 | F1/F5 | S-R1a | P0 | 逐拍 occupancy 账本断言 | 定向 | CV-occ, CV-fire | 账本零失配 |
| TP-1.2 | occ==depth 当拍 push.ready=0，持续 valid 不接收；cmd fire 后次拍 ready 恢复 1 | F5/F8 | S-R1b | P0 | 逐拍断言 ready 与 occ 关系 + 账本 | 定向（边界对齐） | CV-fire(full,·) | 满拍零 push fire，恢复拍可收 |
| TP-2.1 | 压入 A,B,C 后连发 3 cmd，rsp 按 C,B,A 交付 | F1 | S-R2a | P0 | 参考栈 + 有序记分板 | 定向 | CV-lat | 序列全等 |
| TP-2.2 | occ=0 当拍 cmd.ready=0；valid 持续拉高 ≥N+4 拍无 fire、无 rsp | F6/F9 | S-R2b | P0 | 逐拍断言 + 空 pending 队列时 rsp.valid 必 0 | 定向 | CV-fire(empty,·) | 零虚假 rsp |
| TP-2.3 | 每笔 cmd fire 拍 t0，对应 rsp.valid 恰在 t0+N 拍；多笔在途按序一一对应 | F7 | S-R2c | P0 | (期望值,到期拍) 队列逐笔比对 | 定向+随机 | CV-lat, CV-inflight | 延迟/顺序/值三重全等 |
| TP-3.1 | cmd 弹 X 后窗口内（含同拍 S1 与错拍 S2）push Y 复用同地址：rsp=X，后续 pop=Y | F2/F13 | S-R3a、设计 §4.3 S1/S2 | P0 | 参考栈线性化模型比对 | 定向（精确拍级） | CV-reuse, CV-inflight | 旧值交付、无丢失 |
| TP-3.2 | t0 push Y、t0+1 cmd fire：rsp=Y | F2 | S-R3b（S3） | P1 | 同上 | 定向 | CV-inflight(0) | 新值交付 |
| TP-3.3 | 多在途 cmd 穿插 push：各 rsp 按各自 cmd 拍栈顶交付，无丢失/重复/串值 | F2/F15 | S-R3c（S4） | P0 | 参考栈 + 到期队列 + 终检多重集守恒 | 定向骨架+随机 | CV-inflight(≥2) | 零失配 |
| TP-4.1 | occ=1 同拍 push B + cmd fire：rsp=A（旧顶）、B 成新顶、occ 保持 1 | F13 | S-R4a | P0 | 逐拍断言 + 参考栈 | 定向（同拍对齐） | CV-reuse, CV-fire(mid,1,1) | occ 净 0、旧值弹出 |
| TP-4.2 | occ∈[2,depth-1] 同拍双 fire：rsp=旧顶、新元素为下次 pop 数据、occ 不变 | F13 | S-R4b | P1 | 同上 | 定向+随机 | CV-fire(mid,1,1) | 同上 |
| TP-4.3 | 边界双 valid 判定表：occ=0 双 valid→仅 push fire（occ→1）；occ=depth 双 valid→仅 cmd fire（occ→depth-1） | F14 | 设计 §2.3 + R1b/R2b 错误猜测 | P1 | 逐拍断言 fire 组合 | 定向（判定表） | CV-fire(empty,1,0)/(full,0,1) | 非法 fire 零出现 |
| TP-5.1 | 预压 ≥N+2 个后每拍 cmd：每拍 fire，首 rsp 起每拍 valid 直至耗尽 | F12 | S-R5a | P1 | 稳态窗口逐拍 fire/valid 计数 | 定向（满压窗口） | CV-lat | 窗口内零气泡 |
| TP-5.2 | occ 维持 [1,depth-1] 每拍双 fire：两侧每拍 fire、rsp 流水连续、occ 恒定 | F12/F13 | S-R5b | P1 | 满压稳态窗口（≥64 拍）统计 | 定向 | CV-reuse, CV-fire | 双端 fire 率=1.0 |
| TP-5.3 | 空→满连续 push 每拍 fire 1 次 | F12 | R5「push 亦支持每拍 1 次」 | P1 | 逐拍 fire 计数 | 定向 | CV-occ | depth 拍填满 |
| TP-6.1 | 复位释放后 occ=0、cmd.ready=0、push.ready=1、rsp.valid=0 | F10 | S-R6a | P0 | 复位后首采样沿断言 | 定向 | CV-occ(0) | 四条件全真 |
| TP-6.2 | 任意 fire 序列（含同拍）每拍 occ == 累计 push fire − 累计 cmd fire | F1/F10 | S-R6b | P0 | 逐拍账本断言（全 case 常开） | 定向+随机 | CV-occ | 零失配 |
| TP-6.3 | 在途 rsp 未交付时复位：在途废弃、复位后无虚假 rsp、可正常重新使用 | F11 | 设计 §5「在途读直接废弃」 | P1 | 复位后 N+4 拍 rsp.valid 恒 0 + 复用 smoke | 定向（敏感时刻） | CV-rst-inflight | 零虚假 rsp |
| TP-7.1 | readLatency=1、depth=1、depth=3、depth=6 实例化生成 RTL 时 require 失败 | F4 | S-R7a、设计 §6 require | P1 | elaboration 异常捕获（负测试） | 定向（非法注入） | —（编译期） | 全部拒绝、无 RTL 产出 |
| TP-7.2 | 合法参数下累计 ≫depth 次随机 push/cmd 混合流：LIFO/在途不变性/occ 恒成立 | F1/F2/F3 | S-R7b | P0 | 不变式 checker 全程 + 终检 | 约束随机 | CV-wrap, CV-occ | 零失配 |
| TP-8.1 | !valid 期间 payload 为旧值或 X（未定义行为）；valid 拍 payload 恒正确 | F16 | 设计 §8 | P2 观测 | iverilog 波形观测 + valid 拍采样纪律 | 定向（观测） | —（观测项） | 记录实际行为，不做 pass/fail |
| TP-8.2 | 生成 Verilog：读语句与写同 always 块且位于写之前（readFirst 形态，1W1R 同时钟域） | F17 | 设计 §7 A1、§4.2 C2 | P1 | 生成产物静态核对（非仿真） | 定向（产物检查） | —（静态） | 形态符合 |

## 4. case 拆解表（§P4 全字段）

| Case-ID | 覆盖 TP-ID | 配置 | 激励与判据要点 | 定向/随机+理由 |
|---------|-----------|------|----------------|----------------|
| T-D0 smoke 基本 LIFO | TP-1.1, TP-2.1, TP-2.3, TP-6.1, TP-6.2 | depth=8, N=2, UInt(16 bits) | 复位后四态断言；push A,B,C（间隔拍）→3 cmd→rsp C,B,A 逐笔延迟==2；账本常开 | 定向：P0 最短路径首通 |
| T-D1 满/空边界 | TP-1.1, TP-1.2, TP-2.2, TP-5.3, TP-6.2 | depth=8, N=2 | 连推 8 笔至满（每拍 fire）；满拍持续 push.valid 4 拍零 fire；cmd 1 笔→次拍 ready 恢复；连 pop 至空；空拍持续 cmd.valid ≥N+4 拍零 fire 零 rsp | 定向：边界对齐+稀缺时刻（满/空当拍语义） |
| T-D2 occ=1 同拍槽复用 | TP-4.1, TP-3.1(S1) | depth=8, N=2 | 压 A；同拍 push B + cmd（同一 wake 写入两端口）→rsp=A、occ 恒 1；再 pop→B | 定向：精确拍级对齐，随机撞中不稳 |
| T-D3 中间水位同拍+边界判定表 | TP-4.2, TP-4.3 | depth=8, N=2 | occ=2/4/7 各做同拍双 fire；occ=0 双 valid→仅 push；occ=8 双 valid→仅 cmd | 定向：判定表逐行 |
| T-D4 在途窗口定向 | TP-3.1(S2), TP-3.2, TP-3.3 | depth=8, N=2 与 N=4 | S2：cmd 弹 X，t0+1 push Y 同地址→rsp=X、后续 pop=Y；S3：push 先 cmd 后→新值；S4：连发 3 cmd 在途穿插 2 push 的确定序列 | 定向：单拍窗口事件，随机难精确复现 |
| T-D5 稳态吞吐 | TP-5.1, TP-5.2 | depth=16, N=2 | 预压 N+4 笔后连续 cmd 至耗尽（零气泡窗口）；再维持 occ=8 双端每拍 fire ≥64 拍（occ 恒定、fire 率 1.0） | 定向：满压稳态窗口（§17 纪律） |
| T-D6 中途复位 | TP-6.3, TP-6.1 | depth=8, N=2 | 压 4 笔、发 2 cmd 在途未回时 assertReset 5 拍→释放；N+4 拍 rsp.valid 恒 0、四态断言；复用 push/pop 正常 | 定向：复位敏感时刻 |
| T-D7 生成产物核对 | TP-8.2 | depth=8, N=2 编译产物 | 读生成 Verilog：mem 读语句与写同 always 块、读在写前（非阻塞）；非仿真 case | 定向：A1 实证手段（静态检查） |
| T-R1 约束随机 soak | TP-2.1, TP-2.3, TP-3.3, TP-4.1, TP-4.2, TP-6.2, TP-7.2 | depth=8, N=2 | 四要素见下；5000 ops/seed，双端占空比谱切换 | 约束随机：不变式判据+组合空间大+长 soak |
| T-C1 角配置回归 | TP-2.3, TP-3.1, TP-7.2(参数角) | (depth,N) ∈ {(2,2),(8,3),(8,4),(16,2)} | 每角跑 T-D0+T-D1+T-D4 骨架（depth=2 时 TP-4.2 中间水位域为空，N/A 记录） | 定向：确定性角配置锚点 |
| T-N1 非法参数负测试 | TP-7.1 | (depth,N) ∈ {(8,1),(1,2),(3,2),(6,2)} | elaboration/compile 期捕获 require 异常，断言失败消息含参数名；不产出 RTL | 定向：非法激励注入 |
| T-O1 X 态观测 | TP-8.1 | depth=8, N=2, withIVerilog | 复位后未 push 即观察 rsp payload（X 预期）；跑基本 LIFO 确认 valid 拍采样纪律下功能正确；波形留证 | 定向观测：未定义行为只记录不判据 |

**T-R1 随机四要素（vsc 重规划 2026-12-11，API 已按 TB dev@0b135ce 源码核实）**：
1. **约束对象**：`StreamLifoStim extends tb.vsc.RandObj`，字段 `pushEn=randBool` / `cmdEn=randBool` / `payload=rand(16)` / `corner=rand(2)`（0=随机值、1=0x0000、2=0xFFFF，顶层 `ifThen(corner === k){ stmt(payload === 常数) }` 注入；**红线：dist 不得嵌进 ifThen/otherwise 体**——ConstraintDsl.checkNested 声明期即 IAE，已源码核实）。**五档占空比谱（低压/混合/满压/偏push/偏cmd）= 五个顶层 dist 约束块 + enabled 开关**（Randomizer 逐次求解过滤 `b.enabled`，已源码核实）：构造期注册 c_idle/c_mix/c_full/c_push/c_cmd 各自含 pushEn/cmdEn 的 dist 权重；驱动线程在 epoch（64–256 拍，simRandom 定长）边界独占启用当前档。**不用 randomizeWith 逐拍变约束**（结构漂移不利复现，且逐拍拨开关冗长）；不用逐笔拨 constraint_mode 选择权重字段（epoch 级切换，粒度粗、块结构固定）。
2. **checker**：参考栈线性化模型 + (值,到期拍) 有序队列 + 逐拍 occupancy 账本 + illegal 断言（occ=0 cmd fire / occ=depth push fire 即 fail）；终检多重集守恒（push 总数 == pop 总数 + 残余 occ）与 `checkEmptyness` 式清空。**随机化在驱动线程做（每拍 `assert(stim.randomize())`，UNSAT 即失败 §T7.2），不在 checker 回调内**（求解延迟不进采样域）。
3. **seed 策略**：`doSim(name, seed=s)`（SimBootstraps.scala:589 已核实）同时驱 simRandom；case 开头 `stim.setRandState(RandState(s))`（RandObj.scala:167，加载 prng 状态；对象结构固定⇒求解序列可复现，升级冒烟 20261211 已实证双 fresh 同种子逐位一致）；失败 seed 与日志归档，复现命令逐字留存。
4. **样本量依据**：5000 ops/seed ≫ depth=8（回绕 ≥600 轮，CV-wrap goal 10×depth 裕量 60×）；最稀疏随机 bin = occ=depth-1 且双 fire，概率 ≈ (1/9)×0.49 ≈ 0.054 → 期望 ~270 命中/seed ≫1；同拍双 fire（混合/满压档 ≈0.49）期望 ~千次级；S2 窗口（cmd 后 1 拍内 push）混合谱下概率 ≈0.49 → 充足。8 seeds 为稀疏 bin 提供 8× 裕量，且边界 bin 已由 T-D3 定向兜底。求解吞吐：每拍 1 次 solve，5000×8 ≈ 4×10⁴ 次，冒烟 400 次亚秒量级已实证，可接受。

**双向完备检查**：21 个 TP 均有 ≥1 case 与检查载体（TP-7.1/8.1/8.2 为编译期/观测/静态项，无覆盖项已注明理由）；12 个 case 均覆盖 ≥1 TP，无孤儿；P0 TP 专属 smoke：TP-1.1/2.1/2.3/6.1→T-D0，TP-1.2/2.2→T-D1，TP-3.1/4.1→T-D2，TP-3.3→T-D4，TP-6.2→全 case 常开账本，TP-7.2→T-R1(seed1)。

## 5. 覆盖率模型（§P5，从测试点来；vsc 重规划 2026-12-11，声明形态按 dev@0b135ce 源码核实）

无 vsc 限制已解除（栈升级）：功能覆盖以 **vsc CoverGroup** 实现，Scala 账本计数器保留为**断言载体**（逐拍 checker 非覆盖率）兼 vsc 异常时的双保险。

**采样事务与实例化**：`case class LifoCycleTx(occCls: BigInt, occ: BigInt, pushFire: BigInt, cmdFire: BigInt, inflight: BigInt, rspValid: BigInt) extends tb.Transaction`；`class StreamLifoCg(depth: Int, readLatency: Int) extends CoverGroup[LifoCycleTx](CoverageOptions(goal = 100))` 每 case 新建（bins 依赖参数，构造期条件声明）；采样点在 installChecker 的 onSamplings 回调尾部（逐拍 1 次，在全部断言之后；若断言先失败则不会触发 illegal-bin 异常路径）。**非法组合双保险**：checker 先行断言 illegal fire；cross 同时声明 illegalFilters（命中即 IllegalBinException，消息带 group 类名 CoverGroup.scala:133），两条路径均可拦截。

| vsc 项 | 声明（bins/域/filters） | 回链 TP | goal 及依据 |
|--------|------------------------|---------|-------------|
| cp_occ | BinVal("0",0), BinVal("1",1), BinRange("mid",2,depth-2)（**depth<4 不声明**，禁空 Range——BinFinalizer require lo<=hi）, BinVal("d-1",depth-1)（depth=2 与 "1" 重合→条件合并）, BinVal("full",depth)；depth=2 时退化为 [0,1,2] 单值 bins（N/A 记入归档，不降其他 goal） | TP-1.1/1.2/6.1/6.2/7.2 | 全 bin 命中（边界由 T-D1/T-D3 定向兜底） |
| cp_occCls / cp_push / cp_cmd | domain (0,2)/(0,1)/(0,1)，单值 bins（empty/mid/full；fire 0/1） | TP-4.3 | 随 cross 命中 |
| x_fire = cross(Seq(cp_occCls, cp_push, cp_cmd)) | 12 组合中 **4 组合结构不可达**（沿前快照语义：空拍 cmdReady=0 → (empty,·,1) ×2 不可能；满拍 pushReady=0 → (full,1,·) ×2 不可能；首轮 T-R1 实证 8/12 后裁决，2026-12-11）：**ignoreFilters（排分母）+ illegalFilters（万一出现即 IllegalBinException）双声明**——库语义源码核实 CrossModel.scala:92-121（illegal 仅命中抛异常不排除分母，ignore 才排分母），协议禁止组合评审为结构性不可达，非凑达标 ignore | TP-1.2/2.2/4.1/4.2/4.3/5.2 | 合法 **8 组合 100%**（分母 8；红线：不降 goal；illegal 拦截零命中由 checker 断言同步兜底） |
| cp_inflight | iff=pushFire==1；bins [0,1] 单值 + BinRange("2..N-1",2,N-1)（仅 N≥3 声明）+ BinVal("N",N)；depth=2/N=2 角退化同上 | TP-3.1/3.2/3.3 | 全 bin 命中（S2/S4 窗口实证；T-R1 混合谱期望覆盖） |
| cp_reuse | iff=pushFire&&cmdFire，单 bin "both"，atLeast=1 | TP-4.1/4.2/5.2 | 命中（T-D2 定向保证；T-R1 期望千次级） |
| cp_rsp | iff=rspValid，单 bin "delivered"，atLeast=1；延迟精确度由 checker 逐笔断言承载（CV-lat 100% ≡ 零断言失败，断言即覆盖） | TP-2.1/2.3/5.1 | 命中 |

**非 covergroup 项（理由成文，§P5）**：CV-wrap（累计 ops ≥ 10×depth）与 CV-rst-inflight（复位时刻在途>0）是**累计量/复位域事件**，不属于每拍采样事务域，保留 Scala 计数器 + finish/T-D6 断言判据。

**报告与隔离**：finish 时 print `cg.report` + `cg.goalReached` 进日志与运行归档；逐例独立进程运行（§16），天然无跨 case 实例串扰；若同 JVM 循环多 seed 先 `CovergroupRegistry.reset()`（构造期自注册 CoverGroup.scala:27）。

**TP→覆盖映射完备性**：P0/P1 TP 全部有覆盖项或注明非仿真载体（TP-7.1 编译期负测试、TP-8.2 静态核对）；TP-8.1 为观测项不设 goal（未定义行为）。
**不可达组合**：x_fire 4 组合（(empty,·,1)×2/(full,1,·)×2）沿前快照语义下结构性不可达（ignore 排分母 + illegal 拦截 + checker 断言三重双保险）；depth=2/N=2 的退化 bin 构造期条件声明而非 ignoreBins 凑达标（理由：值域为空），其余 bin 不降 goal。

## 6. 追溯矩阵（结果初始 pending，凭运行归档回填）

| 规范条款 | 特性 | TP-ID | Case-ID | 覆盖项ID | 结果 | 证据 |
|----------|------|-------|---------|----------|------|------|
| S-R1a 正常压入 | F1/F5 | TP-1.1 | T-D0, T-D1, T-R1 | CV-occ, CV-fire | **pass** | S,N |
| S-R1b 满反压 | F5/F8 | TP-1.2 | T-D1, T-D3, T-R1 | CV-fire(full,·) | **pass** | S,N（波形实证见 W1） |
| S-R2a 基本 LIFO 顺序 | F1 | TP-2.1 | T-D0, T-R1, T-C1 | CV-lat | **pass** | S,N |
| S-R2b 空栈命令反压 | F6/F9 | TP-2.2 | T-D1, T-D3, T-R1 | CV-fire(empty,·) | **pass** | S,N（W1：空拍 cmd 阻塞 6 拍均 occ=0） |
| S-R2c 响应延迟计数 | F7 | TP-2.3 | T-D0, T-D4, T-R1, T-C1 | CV-lat, CV-inflight | **pass** | S,N（T-R1 CV-lat=2497/2497 逐笔精确 N 拍） |
| S-R3a 窗口内 push 同地址 | F2/F13 | TP-3.1 | T-D2(S1), T-D4(S2), T-C1 | CV-reuse, CV-inflight | **pass** | S（reuse=1664 @ T-R1 s1） |
| S-R3b push 先 pop 后读新值 | F2 | TP-3.2 | T-D4 | CV-inflight(0) | **pass** | S（inflight bin 0=6） |
| S-R3c 多在途穿插 push | F2/F15 | TP-3.3 | T-D4, T-R1 | CV-inflight(≥2) | **pass** | S（N=4 段 bin 3=1、4=1；首轮曾激励不足，见修复归档） |
| S-R4a occ=1 同拍收发 | F13 | TP-4.1 | T-D2, T-R1 | CV-reuse, CV-fire | **pass** | S |
| S-R4b 中间水位同拍收发 | F13 | TP-4.2 | T-D3, T-R1 | CV-fire(mid,1,1) | **pass** | N（第 2 轮；T-D3 12/12/12，cross (mid,1,1)=1664 @ s1） |
| S-R5a 连续弹出无气泡 | F12 | TP-5.1 | T-D5 | CV-lat | **pass** | N（rsp 图案 00111111） |
| S-R5b 同拍收发稳态 | F12/F13 | TP-5.2 | T-D5 | CV-reuse, CV-fire | **pass** | N（64 拍双 fire 率 1.0，occ 恒 8） |
| S-R6a 复位后状态 | F10 | TP-6.1 | T-D0, T-D6 | CV-occ(0) | **pass** | S,N |
| S-R6b 占用数跟踪 | F1/F10 | TP-6.2 | 全 case 账本常开 | CV-occ | **pass** | S,N（全部运行零账本失配） |
| S-R7a 非法读延迟/非 2 幂 depth 拒绝 | F4 | TP-7.1 | T-N1 | —（编译期） | **pass** | N（实测消息见运行归档） |
| S-R7b 长时间回绕运行 | F1/F2/F3 | TP-7.2 | T-R1, T-C1 | CV-wrap, CV-occ | **pass** | S,N（8/8 seed ×5000 ops + 4 角配置） |
| 设计 §2.3 边界双 valid | F14 | TP-4.3 | T-D3 | CV-fire 边界组合 | **pass** | N（空拍仅 push、满拍仅 cmd） |
| 设计 §5 在途复位废弃 | F11 | TP-6.3 | T-D6 | CV-rst-inflight | **pass** | N + **W2 波形实证**（复位前 cmd fire=1、rsp=0；复位后 stack_pointer 峰值 1） |
| 设计 §8 !valid payload 未定义 | F16 | TP-8.1 | T-O1 | —（观测） | **观测完成** | N（Icarus 下未 push 期 payload=0x90a1，valid=0；不做 pass/fail，行为已记录待回填规范） |
| 设计 §7 A1 readFirst 形态 | F17 | TP-8.2 | T-D7 | —（静态） | **pass** | N（生成 RTL mem 读在写前且同一 always 块） |
| R5 push 每拍 1 次 | F12 | TP-5.3 | T-D1 | CV-occ | **pass** | S（T-D1 8 笔逐拍压入无重叠） |

证据列缩写：**S**=`doc/run_archive/20261211_StreamLifo_smoke.md`；**N**=`doc/run_archive/20261211_StreamLifo_nightly.md`；**W1/W2**=同平台边界契约与复位分区波形实证（满/空当拍、复位废弃），**W3/W4**=缺陷 1/2（test 计数与 DUT 占用分歧、沿前快照滞后多写一笔）的直接实证；均在 `doc/debug_archive/20261211_StreamLifo_nightly-tp-hang-and-reset-ledger.md`，**wawk 程序留存 `doc/debug_archive/wawk/`（统计型 4 份 + 逐拍快照型 4 份）+ FST 副本留存 `doc/debug_archive/wave/`（4 份，可重跑复核）+ WaveDrom 逐拍图 7 张（内嵌于同归档各证据小节，每图带 `wavedrom-verify` 注解；转录一致性由 spinal-wawk-debug skill 固化脚本 `scripts/verify_wavedrom.py` 校验为 ALL MATCH）**。

回填日期 2026-12-11：首轮 smoke（T-D4/T-R1 三项）与 nightly（T-D3/T-D6/T-C1×4 三项）共 6 项失败**均为 DV 侧缺陷**，修复后重跑全绿；无 DE 改动、无待裁决 DE 提案（归属结论由 W1/W2 波形证据支撑）。

## 7. 回归分级与收敛判据（§P6/P7）

| 级别 | 内容 | 触发 |
|------|------|------|
| smoke | T-D0, T-D1, T-D2, T-D4 + T-R1(seed=1, 5000 ops) | 每次 RTL/平台改动后 |
| nightly | smoke + T-D3, T-D5, T-D6, T-D7, T-N1, T-C1 + T-R1 seeds{1..8} | 每日/每里程碑 |
| 签核回归 | nightly 全量 + T-O1 + 角配置全扫 + bug 曲线评审 | 签核评审前 |

运行纪律：FST 逐例独立 sbt 进程（`testOnly <Suite> -- -z "<完整用例名>"`，完整名防子串误匹配）；每例周期计超时兜底（fork waitSampling(n) + simFailure）；日志控制台+文件双输出逐行 flush，断言先落盘再抛出。

**签核判据（全部满足）**：
1. 追溯矩阵 21 行全链无空，P0-P2 TP 全 pass（TP-8.1 观测项回填行为记录），证据归档
2. CV-fire 合法 **8 组合** 100%（4 结构不可达组合 ignore+illegal 双声明，illegal 拦截零命中）；CV-occ/CV-inflight 全 bin（参数退化 bin 记 N/A）；CV-lat 100%；CV-wrap/CV-reuse/CV-rst-inflight 达标
3. T-R1 固定 seeds{1..8} 全 pass（样本量依据见 §4）
4. **bug 发现率曲线收敛：连续 3 轮签核回归无新 bug**
5. 假设表 A-DV1..7 全闭环（编译/波形实证回填）
6. 性能判据：T-D5 满压窗口双端 fire 率=1.0、rsp 零气泡（精确判据无容差——吞吐为规范 SHALL 且窗口内占用充足，无统计噪声）

**当前达成状态（2026-12-11 回填，据 smoke / nightly / full 三份运行归档，full 含 R2–R4 三轮）**：

| 判据 | 状态 |
|------|------|
| 1 追溯矩阵全链无空 | **达成**（21 行全 pass／观测完成） |
| 2 覆盖率 goal + 核心 cross 100% + illegal 零命中 | **达成**（8/8 seed `coverage=100.0% goalReached=true`，R2/R3/R4 三轮逐值一致；合法 8 组合全命中；illegal 拦截零触发） |
| 3 固定 seed 集全 pass | **达成**（seeds{1..8}） |
| 4 bug 发现率连续 3 轮收敛 | **轮次达成（3/3）**——修复后全量回归连跑 3 轮（R2/R3/R4，各 22 例）零新缺陷且逐值可复现；证据 `doc/run_archive/logs/20261211_StreamLifo_full_round3.log`、`_round4.log` 与 `20261211_StreamLifo_full.md`「追加收敛轮次」。**注**：若按签核级扩展用例集（角配置随机 soak + seeds 16）重算，轮次需从新集重新起算 |
| 5 假设表全闭环 | **达成**（A-DV2 由首拍读数、A-DV6 由 T-D6+波形 W2、A-DV7 由 T-O1 观测项闭环；A-DV1/3/4/5/8 先前已闭） |
| 6 性能定量判据 | **达成**（T-D5：6 笔 cmd 每拍 fire、rsp 图案 00111111、64 拍双 fire 率 1.0） |

→ **结论：nightly 分级通过（含 full 全量 22/22 连续 3 轮零新缺陷）；尚不构成签核**——判据 1-6 中唯一缺口是**签核级用例集本身**（角配置 `(2,2)/(16,2)` 无随机 soak、T-R1 seeds 仍 8 未扩至 16，另代码覆盖率能力未核实 R-6），详见 `doc/run_archive/20261211_StreamLifo_full.md`「结论与后续」。

## 8. 风险与开放问题

| # | 风险/开放项 | 影响 | 缓解 |
|---|-------------|------|------|
| R-1 | ~~构造签名/io 名假设错误~~ **已闭环**（编译器反馈 2026-12-11：apply(dataType,depth,readLatency)，io 名待仿真首拍实证） | — | A-DV1 已修；A-DV2 由 T-D0 首拍读数闭环 |
| R-7 | ~~SKILL §14 语义跨版本（核实于 1.11.0，现跑 1.15.0）~~ **已闭环**（A-DV8 源码核实 2026-12-11：关键不变式 1.15.0 均一致，含行号） | — | 首轮 smoke 波形交叉验证仍做 |
| R-2 | depth=2 角配置覆盖 bin 退化 | CV-occ/CV-inflight 部分 bin 值域为空 | 评审记 N/A（§5），其余 bin 不降 goal |
| R-3 | iverilog X 态读返回随机值（§14.6） | T-O1 断言不可用 toInt/toBoolean 读 X | 仅 valid 拍采样；X 观测走 VCD 波形 |
| R-4 | Verilator FST 多仿真 SIGSEGV | 同 JVM 第 3 次 doSim 崩溃 | 逐例独立进程（build.sbt testGrouping 已配 + 脚本逐例调用） |
| R-5 | 在途复位时 checker 模型与 DUT 状态失步 | 虚假失配 | resetModel() 显式清零 + 复位期采样门控（A-DV6） |
| R-6 | SpinalSim 后端代码覆盖率能力未核实 | 无法补充代码覆盖率 | 功能覆盖为主判据（§P5）；需要时走源码核实流程，不凭记忆断言 |