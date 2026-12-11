软件管理绝对套餐值，硬件只保存相对字节配额。基线管理接口采用整数 Mbps 的套餐输入，范围 1～400000；停用使用 enable，而非零权重运行。

对所有使能租户，按以下四步换算。这里 `g` 和 `R[i]` 均使用 Mbps 数值，`w[i]` 无单位，`k` 和 `Q[i]` 按字节记：

```text
g = gcd(R[i])                              # 套餐值的最大公约数，单位 Mbps
w[i] = R[i] / g                             # 约分后的整数权重，无单位
k = ceil(MAX_PACKET_BYTES / min(w[i]))      # 每单位权重对应的字节数，向上取整
Q[i] = k * w[i]                             # 每轮字节配额，单位 Byte
```

中文读法：**先把六路套餐约成整数比例，再找一个共同的字节换算因子，让最小配额也足够覆盖最大报文，最后将每路权重乘以该因子**。`min(w[i])` 只在使能租户中取最小权重；这里的小写 k 是换算因子，不是第 7 节统计轮数的大写 K。
# 信号定义
* credit_cfg[i]: 每路接口对应一个,对应原文中的Q。
* credit[i]: 每个接口当前剩余的字节配额,最高位为1时表示负数
* has_credit[i]:表示当前每个通道是否有令牌
* round_loaded[i]: 表示本轮该租户是否已领取配额
* need_refill:标识是否要进行全员令牌充值

# credit_cfg更新与三个必要边界

`credit_cfg[i]` 可在任意周期更新并生效，不需要等待 `need_refill` 或排空旧 info。只有本路握手成功，且本拍需要领取配额（`need_refill=1` 或拍初 `round_loaded[i]=0`）时，才读取握手时有效的 `credit_cfg[i]`，实际加 Q 并扣除整包 length。

配置更新本身不补扣已有 credit，也不清除 round_loaded；本轮已经领取的余额继续使用，下次实际领取时才使用新的 Q。配置立即可见不代表服务比例立即切换。

## 1. 配置与长度始终合法

- `MAX_PACKET_BYTES` 表示允许的最大整包长度，单位为 Byte；每次实际领取使用的 `Q=credit_cfg[i]` 必须满足 `Q>=MAX_PACKET_BYTES`。
- 每条被接受的 info 必须满足 `1<=length<=MAX_PACKET_BYTES`，length 与 Q 均按报文字节计量，不按 info 自身位宽计量。
- 本文采用正余额（credit>0）可授权一包的规则，零余额视为耗尽、走 refill。合法输入下负债下界为 `-MAX_PACKET_BYTES`；未领取者（round_loaded=0）经 `~round_loaded` 项取得调度资格，与余额符号无关；若允许 Q 低于最大包长，就不能继续沿用这一资格判断。
- ## 2. 握手沿采样与同拍更新口径明确

- 本文使用握手采样沿前已经生效的完整 `credit_cfg[i]`；它必须满足调度时钟域的建立、保持时间要求。可任意周期更新不等于允许异步变化或采样到撕裂的多位配置。
- 若 credit_cfg 寄存器与账本在同一时钟沿更新，且没有配置前递，本次握手使用更新前的寄存值，新值从该沿之后生效，供后续握手领取使用。
- 若集成要求本沿接受的配置写入立即用于本沿握手，必须显式前递完整的新配置值，并统一同拍写入优先级，不能默认时序赋值会自动读取新值。
- 配置来自其他时钟域时，由配置接口完成完整配置值的跨时钟域传递；不能对多位 credit_cfg 分别同步后直接组合使用。
- credit 与 round_loaded 使用同一份拍初状态及同一握手事件计算，同沿写回；不能先更新领取标志，再据其新值判断本拍是否加 Q。

## 3. 数据保持与配额更新相互独立

- 输入 `valid=1` 且 `ready=0` 时，上游必须保持 valid 和完整 info（包括 length），直到握手成功。
- 仲裁器已经向下游提出一条 info、但尚未被接受时，必须锁定选中来源并保持输出 valid/info，不能因其他新请求出现而切换来源；仅保持 RR 搜索起点不变不能替代来源锁定。
- 反压期间允许 credit_cfg 更新，不冻结提出 info 时的旧 Q。待握手条目的领取机会必须保留；最终握手时若仍需领取，就使用当时有效的 credit_cfg 加 Q，再扣 length。
- `arb_fire` 表示选中 info 被本核接受的握手，每拍最多接受一路；只有该事件才进行本条 info 的配额结算并推进 RR。若有输出缓冲，其向执行器下发的握手称为 `issue_fire`，不得再次扣费或推进输入 RR。
- # 判断是否需要进行令牌充值
```plantuml
    start
        if((|port_in_valid)&&(!(|(port_in_valid&(has_credit|(~round_loaded))))))then(yes)
            :need_refill=1;
        else(no)
            :need_refill=0; 
        endif
    end
```

令牌充值条件:当前至少一路输入有效，且所有有效通道都已领取本轮配额、余额均为非正（≤0，零余额视为耗尽）时，开启下一轮。
# 每个租户round_loaded维护
```plantuml
    start
        if(port_in_valid[i] && port_in_ready[i])then(yes)
            :round_loaded[i]=1;
        else if((|port_in_valid)&&(!(|(port_in_valid&(has_credit|(~round_loaded)))))) then(yes)
            :round_loaded[i]=0;
        else(no)
            :round_loaded[i]=round_loaded[i];
        endif 
    end
```

# 令牌更新
```plantuml
    start
        if(need_refill)then(yes)
            if(port_in_valid[i])then(yes)
                if(port_in_ready[i])then(yes)
                    :credit[i]=credit[i]+credit_cfg[i]-port_in.length;
                else(no)
                    :credit[i]=credit[i];
                endif
            else(no)
                :credit[i]=min(credit[i],0);
            endif
        else(no)
            if(port_in_valid[i])then(yes)
                if(port_in_ready[i])then(yes)
                    if(round_loaded[i]==0)then(yes)
                        :credit[i]=credit[i]+credit_cfg[i]-port_in.length;
                    else(no)
                        :credit[i]=credit[i]-port_in.length;
                    endif
                else(no)
                    :credit[i]=credit[i];
                endif
            else(no)
                :credit[i]=min(credit[i],0);
            endif
        endif
    end
```

# 判定输入是否能参与调度
```plantuml
    start
        if(port_in_valid[i])then(yes)
            if(need_refill)then(yes)
                :port_in_valid[i]允许参与调度;
            else if(round_loaded[i]==0)then(yes)
                :port_in_valid[i]允许参与调度;
            else if(has_credit[i])then(yes)
                :port_in_valid[i]允许参与调度; 
            else(no)
                :port_in_valid[i]不允许参与调度;
            endif
        else(no)
            :port_in_valid[i]不参与调度;
        endif
    end
```

# 实现结构（定稿）

## 仲裁：资格门控 + 库仲裁器（不自管掩码）

每路资格 `eligible[i] = need_refill | ~round_loaded[i] | has_credit[i]` 经 `continueWhen(eligible[i])` 门控输入流（valid/ready 双向组合门控，SpinalHDL 1.11.0 Stream.scala:452），再接 StreamArbiterFactory：

- **Stream 场景**（每报文占一拍）：`StreamArbiterFactory().roundRobin.transactionLock.on(gated)`——来源锁定在提出时建立（`locked setWhen(output.valid)`），RR 逐 fire 推进
- **Stream[Fragment] 场景**：`StreamArbiterFactory().roundRobin.fragmentLock.on(gated)`——锁定保持到 `fire && last`，RR 逐整包推进

两者均与 `arb_fire` 结算口径一致：结算事件 Stream = `fire`，Fragment = `lastFire`；length 在结算拍采样（Fragment 尾拍有效）。 Factory 的 Lock 原生覆盖「提出→反压→结算」全程来源锁定，无需额外保持寄存器。

## 参数化时序 pipe（可选）

`ByteWrrConfig(m2sPipe = false, s2mPipe = false)` 为 Boolean 开关，控制每路 continueWhen 之后、Factory 之前是否插入一级时序 pipe（false=旁路，默认不插入；只有 0/1，无多级）：

- **顺序：S2M 在前（上游侧）、M2S 在后（下游侧）**——库标准全切组合 `StreamPipe.FULL = s2mPipe().m2sPipe()`（Stream.scala:25-27），`<-/<` 连接符同此（Stream.scala:155-159），AvalonST.pipelined(true,true) 同此
- **S2M**（`s2mPipe()`，Stream.scala:399）：skid 缓冲，`self.ready := rValidN` 纯寄存器输出面向上游，切反向路径
- **M2S**（`m2sPipe()`，Stream.scala:379）：寄存 valid/payload，纯寄存器输出面向仲裁器，切前向路径
- 顺序理由：两侧外部接口均为纯寄存器输出，组合逻辑（skid mux/OR、collapsBubble OR）全部埋入链内终止于寄存器 D 端；反序（m2s→s2m）会使下游 valid=`rValid||!rValidN`、payload=Mux、上游 ready=`rValidN||!rValid`，接口暴露组合逻辑劣化时序
- 完整链路：continueWhen → [S2M] → [M2S] → Factory（各由 Boolean 开关控制，至多一级）
- **结算点不变**：仍在 port_in 握手（Stream=fire，Fragment=lastFire），即「被本核接受」（含 pipe 吸收）；pipe 有序，不改变每端口结算顺序与配额口径；RR 推进仍在 Factory 输出 fire，pipe 仅增加延迟
- 资格门控在 pipe 之前：pipe 输出 valid 已寄存，仲裁器侧天然满足握手保持

## 资格不变式与三条约束

**不变式：已提出端口在 fire 前不会失格。** need_refill 至多单拍脉冲：其为 1 的同一时钟沿将全员（未 fire 者）round_loaded 清 0，次拍选中端口经 `~round_loaded` 接管资格；`has_credit`/`~loaded` 项自身保持到结算。故纯 continueWhen 不会撤回 valid。

必须守住：
1. need_refill 用**原始 valid** 计算，不能用门控后 valid（否则 need_refill→eligible→gated_valid→need_refill 组合环）
2. round_loaded 清零与仲裁共用同一份拍初 need_refill，同沿写回
3. Fragment 的 round_loaded 置位必须与尾拍结算同事件（lastFire），不能首拍 fire 就置 1——否则 refill 获资格端口在包中途出现 loaded=1 且 credit 未扣的失格窗口，fragmentLock 下死锁

## 账本更新口径

- credit / has_credit / round_loaded 均读拍初状态、同沿写回
- 结算拍：`credit += (need_refill || ~round_loaded) ? Q : 0`，再 `credit -= length`；Q 取结算拍有效的 credit_cfg
- round_loaded：`when(settle) := True elsewhen(need_refill) := False`，否则保持（显式优先级，fire 优先；不用 setWhen/clearWhen 书写顺序表达隐式优先级）
- 非结算拍且无效端口：`credit = min(credit, 0)`（轮内 use-it-or-lose-it，防囤积突发）
- has_credit 为伴生寄存器：`has_credit := !credit_next.msb && credit_next.asBits.orR`（正余额 credit>0：符号位 0 且非零，位运算实现不用比较器），与 credit 同沿写回，仲裁路径只读寄存器输出；初值 False（credit 初值 0）

## 位宽

- `cfgWidth = log2Up(qMax+1)`；`lengthWidth = log2Up(MAX_PACKET_BYTES+1)`；`creditWidth = cfgWidth+1`（SInt）
- UInt→SInt 必须先 `resize(creditWidth)` 零扩展再 `asSInt`（避免 qMax=2^m-1 时 MSB=1 误判为负）
- 范围不变式：loaded=0 ⟹ credit≤0；credit∈[-MAX_PACKET_BYTES, qMax]，结算结果必落 creditWidth 内，加法经扩展位宽计算后 resize 截回

## 组件划分

- `ByteWrrConfig(portNumber, qMax, maxPacketBytes)`：require qMax>=maxPacketBytes、portNumber>=2
- `ByteWrrCore`（Area，协议无关）：输入每路 valid/settle_fire/length/credit_cfg，输出 eligible；实现账本与 need_refill，两场景共用同一份状态机
- `StreamByteWrr` / `StreamFragmentByteWrr`（Component）：协议包装，派生结算事件，门控 + Factory
- 载荷泛型 `T <: Data` + `lengthOf: T => UInt` 提取函数；enable 停用由上游软件保证（停用租户不供数），不进调度核