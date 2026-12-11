# 让每个字节都公平：字节粒度加权轮询调度器的 SpinalHDL 设计与实现

> 两个租户买了"等权"套餐，一个发大包、一个发小包，结果带宽份额变成了 23:1——这不是 bug，这是"按包轮询"与生俱来的陷阱。本文介绍一个字节粒度的加权轮询（Byte-granularity WRR）调度器：从算法原理、三个"不这么做就出事"的反例，到 SpinalHDL 实现与白盒仿真验证。全文配 8 张图（含 3 张反例推演图），代码与仿真均已在工程中落地。

---

## 一、背景：为什么要做字节粒度的 RR？

### 1.1 "等权"的陷阱：按包轮询 ≠ 按字节公平

轮询（Round-Robin）是硬件仲裁器里最朴素的公平策略：你发一个、我发一个，轮流坐庄。在定长信元（cell）的世界里它确实公平——ATM 交换、片上网络定长 flit 仲裁都靠它。

但真实世界的报文是**变长**的。看一个极端例子：租户 A 全发 1500B 大包，租户 B 全发 64B 小包（ACK、心跳、控制报文），两者权重相同。包数 RR 的输出时间线按字节展开后是这样的：

![包数 RR 的字节份额陷阱](images/byte_wrr/fig1_background.png)

A、B 各发一包，包数份额 1:1，看起来无可指摘；但字节份额是 1500:64 ≈ **23:1**。B 买了和 A 一样的套餐，实际只拿到 4% 的带宽。反过来，如果 B 的套餐本该只有 A 的一半，包数 RR 连"一半"都给不出来——它根本不知道"字节"为何物。

**问题的本质：公平的计量单位错了。** 带宽的商业单位是 Mbps（字节/秒），调度器的公平单位也必须是字节，而不是包。

### 1.2 已有 meter 限速，为什么还要 byte WRR？

在网络报文处理里，这是一个绕不开的疑问：每个租户入口已经挂了 meter（令牌桶 policing，如 srTCM/trTCM）限速，长期速率都被锁死了，调度层再做字节 WRR 是不是重复建设？

不是。因为两者回答的是不同的问题。meter 回答的是"**这个租户的流量合不合规**"：长期平均速率 + 突发额度（桶深 CBS/EBS）。而工程实践中桶深往往配得很大——要容纳 TCP 慢启动与突发业务、避免误丢合规包，CBS 配到 MB 级、几十毫秒线速量级都很常见。

大桶深意味着：一个满桶的租户可以**按线速瞬时释放 CBS 字节**，而这波突发在 meter 口径下完全合规，meter 会放行。但 meter 不回答第二个问题："**多个租户同时合规、同时想发时，共享链路瞬时怎么分？**"这个问题被留给了调度器。

看一个具体例子：10G 链路，租户 A 的 CBS=1MB，攒满桶后一波 800μs 的线速突发。这波突发在 meter 口径下完全合规，但到了共享链路上，不同调度器给 B 的待遇完全不同：

- **FIFO**：若突发入队快于链路排空（入口线速高于共享出口、或多路突发叠加），整波 1MB 在队列里形成积压，B 的报文只能排在积压之后，最坏等待接近整波突发时长 800μs——这是字面意义上的"排在 A 后面"；
- **包数 RR**：B 确实能逐包插到 A 中间（每次只等一个大包），**但每轮只拿到 64B 对 1500B ≈ 4% 的字节份额**；若 B 的应得份额是 50%，欠账会以 (50%−4%)×10G 的速度累积成 B 自己的积压，800μs 突发结束时延迟已堆到数百 μs——B 不是排在 A 后面，而是被 A 的大包"饿"出了队列。

两种失效模式不同，根因相同：**meter 只裁定 A 合规，不裁定 A 的合规突发在共享链路上能挤占 B 多少**。A 全程没有违规，meter 救不了 B。

![meter 与 byte WRR 的分工](images/byte_wrr/fig10_meter.png)

这就是"meter 对瞬时突发做不到好隔离"的真面目：它隔离的是每个租户自己的长期行为，不是租户之间在共享链路上的瞬时争抢；桶深越大，合规突发的破坏力越强，租户间隔离越依赖调度器的粒度。

byte WRR 把瞬时垄断封顶在"轮"：每轮配额 Q 由权重比与最大包长换算而来（本文示例为 KB 量级），通常远小于 meter 桶深；且 use-it-or-lose-it（空闲钳位 `min(credit, 0)`）不允许跨轮囤积——**调度器自己不能变成第二个"深桶"**。于是无论 A 的 meter 桶多大、合规突发在调度入口积压多少，它连续垄断至多一轮配额，B 的最坏等待 ≈ ΣQ/链路速率（例中 μs 量级），与 CBS 无关；同时 B 每轮按 Q_B 领取字节配额，份额不被大包挤压——**FIFO 的队头阻塞与包数 RR 的份额饥饿被同时堵死**。

一句话分工：**meter 是每租户的准入 policing，管"你能发多少、能攒多大突发"；byte WRR 是共享链路上租户间的调度隔离，管"大家同时想发时你一次能垄断多久"**。桶深与轮配额，一纵一横，互补而非冗余——这也是本方案把 byte WRR 放在 meter 之后的出发点。

### 1.3 我们要解决的具体问题

本文的调度器面向这样一个场景：多租户共享一条输出链路，**软件管理绝对套餐值（整数 Mbps，1～400000），硬件只保存相对字节配额**。围绕这个场景，需求清单如下：

1. **字节公平**：稳态下各租户输出字节份额 ≈ 配额比例，与包长分布无关；
2. **变长包友好**：1B 到 MAX_PACKET_BYTES 的任意整包都能被调度，不被"余额不足整包"卡死；
3. **流协议合规**：valid/ready 握手，反压期间来源锁定、不撤 valid；分片（Fragment）场景整包不交织；
4. **配置热更新**：套餐任意周期可改，不排空、不复位，下次领取配额时自然生效；
5. **时序可收敛**：仲裁路径只读寄存器输出，可选 pipe 切组合路径，且接口不暴露组合逻辑；
6. **瞬时隔离**：单租户合规突发的连续垄断被轮配额封顶，不被 meter 桶深绑架（见 1.2）。

经典 DWRR（Deficit WRR）也是字节基的，但它的"每轮给所有 backlog 队列统一加 quantum、deficit 够整包才发"的口径，与上面第 2、4、5 条并不完全合拍。本方案做了一个面向硬件流仲裁的变体：**惰性领取 + 资格门控 + 库仲裁器组合**。后面会看到，这三个选择各自对应一个不得不防的反例。

### 1.4 软硬件分工：四步换算

软件把 Mbps 套餐换算成硬件配额 Q（即 `credit_cfg[i]`），只需四步：

```text
g = gcd(R[i])                              # 套餐值的最大公约数，单位 Mbps
w[i] = R[i] / g                             # 约分后的整数权重，无单位
k = ceil(MAX_PACKET_BYTES / min(w[i]))      # 每单位权重对应的字节数，向上取整
Q[i] = k * w[i]                             # 每轮字节配额，单位 Byte
```

中文读法：**先把各路套餐约成整数比例，再找一个共同的字节换算因子，让最小配额也足够覆盖最大报文，最后将每路权重乘以该因子**。

第三步的 `ceil` 是整个方案的"地基"：它保证 **Q ≥ MAX_PACKET_BYTES** 恒成立。为什么这条不等式值得单独强调？因为它是后文"负债下界""位宽封闭""零余额视为耗尽"等一系列口径的前提——地基一松，上面的楼全塌。停用租户用 enable 管理（不供数），不进调度核。

---

## 二、算法原理：一本账、三个信号、三个反例

### 2.0 信号与账本

硬件侧每个租户维护一本"字节账"：

| 信号 | 含义 |
|---|---|
| `credit_cfg[i]` | 每轮字节配额 Q，软件可任意周期更新 |
| `credit[i]` | 当前剩余字节配额（SInt，最高位为符号位） |
| `has_credit[i]` | 伴生寄存器：credit > 0（正余额才算有令牌，**零余额视为耗尽**） |
| `round_loaded[i]` | 本轮是否已领取过配额 |
| `need_refill` | 组合脉冲：是否开启下一轮（全员重获领取资格） |

一个租户在一轮里的生命周期只有三个状态：

![一轮生命周期](images/byte_wrr/fig3_round.png)

注意两个设计选择：

- **惰性领取**：不是每轮开始给所有人统一加 Q，而是**谁第一次结算（握手成功）谁才加 Q**。没领过的租户凭 `~round_loaded` 获得调度资格，与余额符号无关；
- **use-it-or-lose-it**：空闲通道（`valid=0` 且非结算拍）的余额被钳位 `min(credit, 0)`，正余额不许跨空闲期囤积。

资格判定与充值条件是整个状态机的心脏：

```text
eligible[i]  = need_refill | ~round_loaded[i] | has_credit[i]
need_refill  = (|valid) && !( |(valid & (has_credit | ~round_loaded)) )
```

翻译成人话：**当前至少一路有请求，且所有有请求的通道都"已领取且耗尽"时，才开下一轮**；而每一路的调度资格由三项并联保障——refill 拍、本轮未领取、还有余额。

下面用三个反例与一条不变式说明：这三个信号为什么长这样，改一处会付出什么代价。

### 2.1 反例一：去掉 round_loaded，只用 has_credit 门控

最直觉的"简化"：资格 = 有余额，没余额就等 refill。看起来闭环了，跑一下等权双通道（Q=256B、定长 64B、两路饱和）：

![去掉 round_loaded 的反例](images/byte_wrr/fig4_loaded.png)

逐拍推演错误版：第 1 拍全员耗尽触发 refill，RR 选中 A，A 结算加 Q 后 credit=192>0；**第 2 拍起 refill 回落为 0（因为 A 还"活着"），而 B 的 has_credit=0——B 被锁在门外**。此后 A 连续独占总线 4 拍把 256B 花光，B 才有机会领配额，再独占 4 拍……输出变成 `AAAABBBB` 的批处理垄断。

长期字节比例居然还是对的（1:1），但代价藏在延迟里：B 的服务间隔从 1 拍恶化到 4 拍；若权重悬殊（Q_A=4096、包长 1B），**低权重租户要干等 4096 拍才轮到一次**——对延迟敏感的小包租户这是灾难。

本方案中 B 凭 `~round_loaded` 在第 2 拍就领到本轮配额，之后两路都有正余额，RR 逐拍交替，输出严格 `ABAB`（仿真 T3 实测 800 包零偏差）。

**结论：`round_loaded` 的职责是保证"每轮每路都有一次领取机会"，把 RR 的交替粒度从"配额批"细化到"包"。** 它不是余额的冗余副本，而是轮内资格的独立来源。

### 2.2 need_refill：单拍脉冲与同沿清零

need_refill 的输入用**原始 valid**：它描述的是"上游有没有请求"，与"本核放不放行"无关；门控结果只进仲裁器，不再反馈。此外它还有两条容易忽视的口径：**至多单拍脉冲，且清零 round_loaded 与仲裁共用同一份拍初值、同沿写回**。这两条共同支撑一个资格不变式：

> **已提出的端口，在 fire 之前不会失格。**

推演：refill=1 的那一拍，端口 P 凭 refill 项获得资格、被仲裁器提出；同一时钟沿，所有未结算端口的 `round_loaded` 清 0；次拍 refill 回落，但 P 凭 `~round_loaded` 无缝接管资格，直到结算。资格三项像接力棒一样交接，**纯资格门控因此不会在包中途撤回 valid**——这是它能直接接库仲裁器的前提。若清零晚一拍、或仲裁与账本各用一份 refill，接力就会出现空窗，反压下的来源锁定随之破裂。

### 2.3 反例二：先置位 round_loaded，再判断是否加 Q

令牌更新的领取条件是 `take_quota = need_refill || !round_loaded`。这里有一个同沿竞争的经典陷阱：**round_loaded 的置位和 take_quota 的判断，必须都读拍初值**。如果实现成"先写标志、再用新值判断"：

![同沿竞争反例](images/byte_wrr/fig7_race.png)

拍初 `refill=0、loaded_B=0、credit_B=0`，B 本拍结算 len=64、Q=256。正确口径下 B 是本轮首次领取，credit=0+256-64=192，继续参与本轮调度。错误口径下 loaded 先被置 1，take_quota 用新值算出 0，**Q 没有加上**，credit=0-64=-64：B 带着"已领取"的标志和负余额本轮失格，256B 配额凭空蒸发。逐轮累积下去，加权比例失真，极端时退化成"每轮只发一包"。

所以代码里所有寄存器**读拍初状态、同沿写回**，`round_loaded` 用显式优先级书写：结算 fire 置位优先，其次 refill 清零，否则保持——不用 setWhen/clearWhen 的书写顺序去赌隐式优先级。

令牌更新还有两条配套口径：

- **空闲钳位 `min(credit, 0)`**：反例是"囤积突发"。某租户轮末剩 +200B 后空闲一千拍，若余额保留，它回归瞬间先白发 200B 账外字节，别的租户当轮份额被挤占。钳位后空闲即清零，回归租户从干净状态重新领取，公平性不被历史余额绑架。
- **Q ≥ MAX_PACKET_BYTES 与位宽封闭**：正余额可授权一包、零余额走 refill，于是负债下界被钉死在 `-MAX_PACKET_BYTES`（余额 1B 时发最大包：1-256=-255）。配合范围不变式 `loaded=0 ⟹ credit≤0`，结算结果必落 `[-MAX, qMax]`，`creditWidth = cfgWidth+1` 一位不多一位不少。仿真 T7 用定向序列（len=255 → credit=1，再 len=256 → credit=-255）逐拍断言这条下界。

### 2.4 反例三：Fragment 场景在首拍 fire 置位 round_loaded

分片传输时 length 只在尾拍有效，结算事件必须是 `lastFire`。如果有人把 round_loaded 的置位提前到首拍 fire（"反正包已经开始发了"），会制造一个死锁窗口：

![Fragment 首拍置位死锁反例](images/byte_wrr/fig6_frag.png)

T0 拍 refill=1，P0 凭 refill 项获资格、首拍 fire；错误版在此置 loaded=1，而 credit 尚未扣（length 尾拍才有效）。T0 沿其余端口 loaded 清 0，于是 T1 拍 refill 回落；P0 三项资格全灭：`refill=0、loaded=1、has_credit=0`。**包传到一半，门控把 valid 撤了**——而 fragmentLock 仲裁器已经锁定 P0、正等它的后续分片：整包永远传不完，死锁。

正确版置位与结算同事件（lastFire）：T1/T2 拍 P0 凭 `~loaded` 保持资格，整包连续传完，尾拍一次性扣费置位。**"置位与结算同事件"不是风格偏好，是 fragmentLock 下的活命条件。**

三个反例加一条不变式，汇总成一句话：**资格三项接力、refill 单拍同沿、领取读拍初值、置位随结算**——这四条口径守住，状态机才闭合。

---

## 三、SpinalHDL 实现与仿真验证

### 3.1 三层组件划分：账本与协议分离

![架构](images/byte_wrr/fig2_arch.png)

代码分三层，各管一件事：

```scala
case class ByteWrrConfig(portNumber: Int, qMax: Int, maxPacketBytes: Int,
                         m2sPipe: Boolean = false, s2mPipe: Boolean = false) {
  require(portNumber >= 2, ...)
  require(qMax >= maxPacketBytes, ...)   // Q>=MAX 的地基在 elaboration 期就焊死
  val cfgWidth: Int = log2Up(qMax + 1)
  val creditWidth: Int = cfgWidth + 1    // SInt，覆盖 [-MAX_PACKET_BYTES, qMax]
}
```

- **`ByteWrrConfig`**：参数与位宽推导，非法配置在 elaboration 期 require 报错，不留到仿真；
- **`ByteWrrCore`（Area，协议无关）**：只认 `valid / settle_fire / length / credit_cfg` 四组抽象信号，输出 `eligible`。账本状态机只此一份，Stream 与 Fragment 两场景共用，**杜绝口径分叉**；
- **`StreamByteWrr` / `StreamFragmentByteWrr`（Component）**：协议包装层，唯一职责是派生结算事件（Stream=fire，Fragment=lastFire）并把资格接上数据通路。

Area 而非 Component 的选择很关键：账本不需要自己的 io 边界，它作为"逻辑区域"嵌入包装层，信号直连、零层级开销，同时保持独立命名空间与可测试性（仿真侧 `core.credit` 直接 simPublic）。

载荷侧用泛型 + 提取函数解耦：

```scala
class StreamByteWrr[T <: Data](config: ByteWrrConfig,
    payloadType: HardType[T], lengthOf: T => UInt) extends Component
```

调度核不关心载荷长什么样，"包长在哪"由使用者用 `lengthOf` 注入。换个总线协议、换个 payload 结构，调度核一行不改。

### 3.2 完整实现：ByteWrr.scala

下面是该组件的完整源码（含四个生成入口）。注释即口径注脚：账本的拍初读/同沿写回、显式优先级、零扩展、伴生寄存器，均可与第二章的推演逐行对照阅读：

```scala
package libext.streamExt

import spinal.core._
import spinal.lib._

/**
 * 面向字节的带权重 RR 调度配置
 *
 * 软件按 doc/byte_wrr.md 四步换算得到每路配额 Q（credit_cfg），本核只保存相对字节配额：
 *   g = gcd(R[i]); w[i] = R[i]/g; k = ceil(MAX_PACKET_BYTES/min(w[i])); Q[i] = k*w[i]
 *
 * @param portNumber     输入通道数（>=2，单通道无仲裁意义且 Factory 的 chosen 位宽为 0）
 * @param qMax           软件可能下发的最大配额 Q，要求 qMax >= maxPacketBytes
 * @param maxPacketBytes 最大整包长度 MAX_PACKET_BYTES，被接受报文须满足 1<=length<=MAX_PACKET_BYTES
 * @param m2sPipe        是否在每路 S2M 之后（下游侧）插入一级 M2S（寄存 valid/payload，纯寄存器输出面向仲裁器）
 * @param s2mPipe        是否在每路 continueWhen 之后（上游侧）插入一级 S2M（skid 缓冲，寄存 ready，纯寄存器输出面向上游）
 */
case class ByteWrrConfig(portNumber: Int, qMax: Int, maxPacketBytes: Int,
                         m2sPipe: Boolean = false, s2mPipe: Boolean = false) {
  require(portNumber >= 2, s"portNumber $portNumber is less than 2")
  require(maxPacketBytes >= 1, s"maxPacketBytes $maxPacketBytes is less than 1")
  require(qMax >= maxPacketBytes, s"qMax $qMax must be >= maxPacketBytes $maxPacketBytes (Q>=MAX_PACKET_BYTES)")

  val cfgWidth: Int = log2Up(qMax + 1)
  val lengthWidth: Int = log2Up(maxPacketBytes + 1)
  val creditWidth: Int = cfgWidth + 1 // SInt，覆盖 [-MAX_PACKET_BYTES, qMax]
}

/**
 * 调度核账本（协议无关 Area）
 *
 * 实现 doc/byte_wrr.md 的 credit/has_credit/round_loaded/need_refill 状态机与资格判定，
 * 两场景（Stream / Stream[Fragment]）共用，杜绝口径分叉。仲裁本身不在本核内：
 * 输出 eligible 由包装层经 continueWhen 门控后接 StreamArbiterFactory。
 *
 * 关键口径（均经源码核实与逐拍推演，见文档「实现结构（定稿）」）：
 *  - need_refill 用原始 valid 计算（不能用门控后 valid，否则组合环），至多单拍脉冲
 *  - 全部寄存器读拍初状态、同沿写回；round_loaded 清零与仲裁共用同一份拍初 need_refill
 *  - settle_fire 由包装层派生：Stream=fire，Fragment=lastFire（round_loaded 置位与结算同事件）
 *  - 资格不变式：已提出端口 fire 前不会失格（refill 沿清 loaded，次拍 ~loaded 接管）
 *
 * @param portValid    每路原始 valid（未经门控）
 * @param settleFire   每路结算事件（每拍至多一路有效）
 * @param packetLength 每路包长，结算拍有效（Fragment 场景尾拍采样）
 * @param creditCfg    每路配额 Q，结算拍采样当时有效值
 */
private class ByteWrrCore(config: ByteWrrConfig)(
    portValid: Vec[Bool],
    settleFire: Vec[Bool],
    packetLength: Vec[UInt],
    creditCfg: Vec[UInt]
) extends Area {
  import config._

  /*** 账本寄存器 ***/
  // credit 初值 0，has_credit 伴生初值 False（0 非正余额），round_loaded 初值 False
  val credit = Vec(RegInit(S(0, creditWidth bits)), portNumber)
  val has_credit = Vec(RegInit(False), portNumber)
  val round_loaded = Vec(RegInit(False), portNumber)

  /*** need_refill：所有 valid 通道均已领取且余额非正（≤0）时开启下一轮（组合脉冲） ***/
  // 必须用原始 portValid，门控后 valid 会形成 need_refill→eligible→gated_valid→need_refill 组合环
  val active_term = Vec((0 until portNumber).map(i => portValid(i) && (has_credit(i) || !round_loaded(i))))
  val need_refill = portValid.orR && !active_term.orR

  /*** 每路资格（不含 valid，continueWhen 内部与 valid 相与） ***/
  val eligible = Vec((0 until portNumber).map(i => need_refill || !round_loaded(i) || has_credit(i)))

  /*** 账本更新：同拍初态、同沿写回 ***/
  val credit_next = Vec(SInt(creditWidth bits), portNumber)
  for (i <- 0 until portNumber) {
    // 领取条件：本轮首次（need_refill 或拍初未领取）则加 Q，否则仅扣 length
    val take_quota = need_refill || !round_loaded(i)
    // UInt→SInt 必须先 resize 零扩展再 asSInt，避免 qMax=2^m-1 时 MSB=1 误判为负
    val q = creditCfg(i).resize(creditWidth).asSInt
    val len = packetLength(i).resize(creditWidth).asSInt

    credit_next(i) := credit(i)
    when(settleFire(i)) {
      // 范围不变式：loaded=0 ⟹ credit<=0，故 credit+Q-len ∈ [-MAX, qMax]，
      // 加法在扩展位宽上计算后 resize 截回 creditWidth 不丢信息
      credit_next(i) := (credit(i) + (take_quota ? q | S(0, creditWidth bits)) - len).resize(creditWidth)
    } elsewhen(!portValid(i)) {
      // 非结算拍对真空闲通道钳位 min(credit,0)：轮内 use-it-or-lose-it，防囤积突发
      credit_next(i) := credit(i).msb ? credit(i) | S(0, creditWidth bits)
    }

    credit(i) := credit_next(i)
    // 伴生寄存器：正余额（credit>0）即有令牌 = 符号位为 0 且非零，位运算实现避免比较器
    // 与 credit 同沿写回，仲裁路径只读寄存器输出
    has_credit(i) := !credit_next(i).msb && credit_next(i).asBits.orR

    // 显式优先级（与文档流程图一致）：结算 fire 置位优先，其次 refill 清零，否则保持
    when(settleFire(i)) {
      round_loaded(i) := True
    } elsewhen(need_refill) {
      round_loaded(i) := False
    }
  }
}

/**
 * Stream 场景包装：每个报文占一拍，info 含 length
 *
 * 结算事件 = fire（单拍即整包），RR 逐 fire 推进（transactionLock）。
 * 来源锁定由 Factory 在提出时建立（locked setWhen(output.valid)），反压期间不切换来源。
 *
 * @param payloadType 载荷类型（须含 length 字段，由 lengthOf 提取）
 * @param lengthOf    从载荷提取包长（字节计），握手拍有效
 */
class StreamByteWrr[T <: Data](config: ByteWrrConfig, payloadType: HardType[T], lengthOf: T => UInt) extends Component {
  val io = new Bundle {
    val port_in = Vec(slave Stream (payloadType), config.portNumber)
    val port_out = master Stream (payloadType)
    val credit_cfg = Vec(in UInt (config.cfgWidth bits), config.portNumber)
  }
  noIoPrefix()

  /*** 结算事件与包长采样（单拍包：fire 即结算） ***/
  val settle_fire = Vec(io.port_in.map(_.fire))
  val packet_length = Vec(io.port_in.map(p => lengthOf(p.payload)))

  /*** 账本与资格 ***/
  private[streamExt] val core = new ByteWrrCore(config)(Vec(io.port_in.map(_.valid)), settle_fire, packet_length, io.credit_cfg)

  /*** 资格门控 + 参数化时序 pipe + 库仲裁器（不自管掩码） ***/
  // 顺序 S2M 在前、M2S 在后（库标准 StreamPipe.FULL / <-/<，Stream.scala:25-27/155-159）：
  // s2m 寄存 ready 纯寄存器输出面向上游，m2s 寄存 valid/payload 纯寄存器输出面向仲裁器，
  // 组合逻辑（skid mux/collapsBubble OR）全部埋入链内终止于寄存器 D 端；反序会在接口暴露 OR/Mux
  // 结算点仍在 port_in 握手（被本核接受，含 pipe 吸收），pipe 有序不改变每端口结算顺序
  val gated = io.port_in.zip(core.eligible).map { case (p, e) =>
    val s0 = p.continueWhen(e)
    val s1 = if (config.s2mPipe) s0.s2mPipe() else s0
    if (config.m2sPipe) s1.m2sPipe() else s1
  }
  io.port_out << StreamArbiterFactory().roundRobin.transactionLock.on(gated)
}

/**
 * Stream[Fragment] 场景包装：原始报文分片传输，length 尾拍有效
 *
 * 结算事件 = lastFire（尾拍结算），RR 逐整包推进（fragmentLock 锁定到 fire && last）。
 * round_loaded 置位与结算同事件（lastFire），不得首拍 fire 置 1——否则 refill 获资格
 * 端口在包中途出现 loaded=1 且 credit 未扣的失格窗口，fragmentLock 下死锁。
 *
 * 输入契约：包内 fragment 连续（valid 不中途撤回），length 仅尾拍有效。
 *
 * @param payloadType 分片载荷类型（须含 length 字段，由 lengthOf 提取）
 * @param lengthOf    从分片载荷提取包长（字节计），尾拍采样
 */
class StreamFragmentByteWrr[T <: Data](config: ByteWrrConfig, payloadType: HardType[T], lengthOf: T => UInt) extends Component {
  val io = new Bundle {
    val port_in = Vec(slave Stream (Fragment(payloadType)), config.portNumber)
    val port_out = master Stream (Fragment(payloadType))
    val credit_cfg = Vec(in UInt (config.cfgWidth bits), config.portNumber)
  }
  noIoPrefix()

  /*** 结算事件与包长采样（尾拍结算：lastFire 采样 length） ***/
  val settle_fire = Vec(io.port_in.map(_.lastFire))
  val packet_length = Vec(io.port_in.map(p => lengthOf(p.fragment)))

  /*** 账本与资格（与 Stream 场景共用同一份状态机） ***/
  private[streamExt] val core = new ByteWrrCore(config)(Vec(io.port_in.map(_.valid)), settle_fire, packet_length, io.credit_cfg)

  /*** 资格门控 + 参数化时序 pipe + 库仲裁器（fragmentLock 逐整包推进） ***/
  // 顺序 S2M 在前、M2S 在后（库标准 StreamPipe.FULL / <-/<）：两侧接口均为纯寄存器输出
  // 结算点仍在 port_in 尾拍握手（lastFire），pipe 有序不改变每端口结算顺序
  val gated = io.port_in.zip(core.eligible).map { case (p, e) =>
    val s0 = p.continueWhen(e)
    val s1 = if (config.s2mPipe) s0.s2mPipe() else s0
    if (config.m2sPipe) s1.m2sPipe() else s1
  }
  io.port_out << StreamArbiterFactory().roundRobin.fragmentLock.on(gated)
}

/*** 生成入口 ***/
object StreamByteWrrApp extends App {
  // 演示：4 通道，qMax=4096B，最大包 256B，载荷以 9bit UInt 直接表示 length
  SpinalSystemVerilog(new StreamByteWrr(ByteWrrConfig(4, 4096, 256), UInt(9 bits), (p: UInt) => p))
}

object StreamFragmentByteWrrApp extends App {
  SpinalSystemVerilog(new StreamFragmentByteWrr(ByteWrrConfig(4, 4096, 256), UInt(9 bits), (p: UInt) => p))
}

/*** 时序优化变体生成入口（M2S=1 + S2M=1，独立模块名避免覆盖默认变体 RTL） ***/
object StreamByteWrrPipedApp extends App {
  SpinalSystemVerilog(new StreamByteWrr(ByteWrrConfig(4, 4096, 256, m2sPipe = true, s2mPipe = true), UInt(9 bits), (p: UInt) => p).setDefinitionName("StreamByteWrrPiped"))
}

object StreamFragmentByteWrrPipedApp extends App {
  SpinalSystemVerilog(new StreamFragmentByteWrr(ByteWrrConfig(4, 4096, 256, m2sPipe = true, s2mPipe = true), UInt(9 bits), (p: UInt) => p).setDefinitionName("StreamFragmentByteWrrPiped"))
}
```

### 3.3 仿真：白盒账本模型 + 黑盒记分板

验证分两条独立证据链。

**白盒**：test 侧继承 DUT、`simPublic()` 暴露账本寄存器（main 代码保持纯净），并写了一个逐拍复刻文档状态机的软件参考模型 `WrrLedgerModel`：

```scala
def advance(valid: Array[Boolean], fire: Array[Boolean],
            len: Array[Int], cfg: Array[Int]): Unit = {
  for (i <- 0 until portNumber) {
    val takeQuota = needRefill || !loaded(i)
    nc(i) = if (fire(i)) credit(i) + (if (takeQuota) cfg(i) else 0) - len(i)
            else if (!valid(i)) scala.math.min(credit(i), 0)
            else credit(i)
    nl(i) = if (fire(i)) true else if (needRefill) false else loaded(i)
  }
  // 提交后逐拍断言范围不变式 credit ∈ [-MAX, qMax]
}
```

每个采样沿先比对模型当前态与 DUT 寄存器，再比对组合信号 need_refill/eligible，再 advance 得次态——**三个反例与不变式对应的口径，全部变成逐拍断言**，而不是"跑通了就算对"。

**黑盒**：per-port 保序/完整性记分板、字节份额统计、Fragment 整包锁定监视、输出反压稳定性断言。激励共 14 组 testcase，覆盖 4 变体（Stream/Fragment × pipe off/on）：

| 编号 | 场景 | 盯住的口径 |
|---|---|---|
| T1 | 复位初值 | credit=0 / has_credit=F / loaded=F |
| T2 | 单端口独占 | 独占总带宽 + 空闲钳位 |
| T3 | 等权双通道饱和 | 严格交替（反例一） |
| T4 | 4 通道加权公平 | 字节份额 ≈ Q 比例 |
| T5 | 1B/最大包混合，Q=MAX | 长度边界与 Q 下限 |
| T6 | qMax=2^m-1 | UInt→SInt 零扩展 |
| T7 | 负债下界定向序列 | credit ≥ -MAX |
| T8 | refill 单拍脉冲 | 并入 T13 逐拍断言 |
| T9 | 低 ready 概率反压 | 来源锁定、valid/payload 保持 |
| T10 | 运行中随机改 cfg | 下次领取用新值 |
| T11 | Fragment 非尾拍 length=0 | 尾拍采样定向 |
| T12 | Fragment 包中途反压 | 整包不交织 |
| T13 | 随机压力长跑 | 全检查 + 单拍脉冲 |
| T14 | 2:1 最大/最小包长满压力 | 极端包长混合下的字节配比 |

实测数据（Verilator + SpinalSim，稳态窗口内两路始终背压）：

![仿真实测](images/byte_wrr/fig9_sim.png)

T4 日志摘录：Q=[1024,512,256,256]、定长 64B，6000 拍窗口输出字节份额 **0.4992 / 0.2500 / 0.1254 / 0.1254**，目标 0.5/0.25/0.125/0.125，份额偏差 <0.1 个百分点；T14 用 256B 最大包对 1B 最小包、Q=512:256，实测 **0.6681 : 0.3319 ≈ 2:1**——包长相差 256 倍，字节配比依然咬住配额比例。这正是第一节那个 23:1 陷阱的解药。

两个工程细节值得一提：每个 testcase 独立进程运行（Verilator 多仿真共进程抓 FST 波形会 SIGSEGV，进程隔离是血的教训）；日志逐行 flush 落盘到 `simWorkspace/logs/<case>.log`，断言失败前的上下文不随进程丢失——失败日志和波形同等重要。

---

## 四、结语

回看整个设计，美学不在技巧，而在**口径的显式化**：

- 公平的单位是字节，于是有 Q ≥ MAX 的地基和负债下界；
- meter 管合规、WRR 管瞬时分配，于是 policing 与调度各司其职、桶深不绑架隔离；
- 每轮每路一次领取机会，于是有 round_loaded 与资格三项接力；
- 开轮是事件不是电平，于是有 need_refill 单拍脉冲与同沿写回；
- 结算是一个事件，于是有 lastFire 口径与"置位随结算"；
- 口径要可验证，于是有逐拍白盒模型与 14 组黑盒 testcase。

每一条规则背后都站着一个反例：批处理垄断、配额蒸发、包中途死锁。**把反例写进文档、把口径写进代码形状、把断言写进仿真**——这大概就是一个硬件库组件应有的样子。

代码与文档见工程：`src/main/scala/libext/streamExt/ByteWrr.scala`、`doc/byte_wrr.md`；仿真见 `src/test/scala/libext/streamExt/ByteWrrTest.scala`。配图生成脚本在 `doc/images/byte_wrr/gen_figs.py`，欢迎复现与拍砖。