# Tasks

## 1. 设计文档与模块骨架（DE）

- [x] 1.1 重写 `doc/design/StreamLifo.md` 为方案 A：含 spinal-de 全部 REQUIRED 字段，收录 design.md D1–D6、线性化论证（S1–S4 场景矩阵）、readFirst 源码核实引用（1.11.0）与耦合约束。验证：字段逐项对照 skill 清单无缺
- [x] 1.2 新建 `src/main/scala/libext/fifo/StreamLifo.scala`：StreamLifoConfig（require readLatency>=2 / depth 2 幂≥2）、io（push Stream、popCmd Event、popRsp Flow、occupancy）、伴生 object apply 工厂。验证：sbt 编译通过；readLatency=1 生成 RTL 时 require 报错拒绝

## 2. 核心 RTL（DE）

- [x] 2.1 实现指针与存储：stack_pointer 计数（次态聚合 mux，push fire ++ / cmd fire --，同拍净 0）、waddr mux（popCmd.fire ? stack_pointer-1 : stack_pointer）、mem.write、readSync(stack_pointer-1, cmd.fire, readUnderWrite=readFirst)、ready 纯寄存器输出（push_ready_flag/cmd_ready_flag 由次态 msb/orR 派生，取反在 D 端，禁止现态译码直接打拍）；地址显式 resize(log2Up(depth))（Mem 端口位宽硬检查，Mem.scala:870/763），stack_pointer=0 回绕由 enable 门控须注释说明。验证：RTL 生成成功（无位宽 PendingError，ready 由寄存标志驱动无比较器）；对照 design D4 核对同拍收发/满/空三工况赋值分支
- [x] 2.2 实现响应链：rsp.valid = Delay(cmd.fire, N, init=False)、数据 readSync 输出 + Delay(N-1)，返回值单独 val 命名。验证：RTL 生成成功；检查生成 Verilog 中读语句与写同 always 块且位于写之前（readFirst 发射形态，ComponentEmitterVerilog.scala:1414–1423）
- [x] 2.3 代表配置生成检查：N=2/3 × depth=16/1024，SpinalConfig 三件套。验证：各配置 .v 产出无 elaboration 错误，无 memext 依赖混入

## 3. DV 定向验证（spinal-dv）

- [ ] 3.1 搭建 SimEnv/Test 骨架（test 镜像目录，SimEnv 继承 DUT）+ 记分板：cmd fire 拍绑定预期栈顶值，rsp 按 cmd 序一一核对（含 N 拍延迟对齐）。验证：冒烟用例（压 3 发 3 cmd）通过
- [ ] 3.2 定向用例组 A（语义矩阵）：S1 同拍 push+cmd（occupancy=1/中间水位）、S2 延迟窗口内 push 同地址（rsp 必须旧值）、S3 push 先 cmd 后（rsp 新值）、S4 多在途穿插 push。验证：spec 对应场景逐条通过，S2 必要时 wawk 波形证实采样定格
- [ ] 3.3 定向用例组 B（握手边界）：空栈 cmd 反压、满反压与释放、复位后状态、rsp 延迟恰为 N 拍。验证：spec 对应场景逐条通过
- [ ] 3.4 定向用例组 C（吞吐）：预压 >=N+2 后每拍 cmd，rsp 自首个起每拍 valid 无气泡；同拍 push+cmd 稳态 occupancy 恒定。验证：速率统计达标（注意记分板同沿竞争与稳态窗口测量约定）

## 4. 随机回归与归档（spinal-dv）

- [ ] 4.1 约束随机回归：随机 push/cmd 混合（含同拍）、累计超 depth 回绕、N=2/3 两档。验证：记分板零错误（无丢失/重复/串值）、occupancy 逐拍准确
- [ ] 4.2 固化运行脚本（参照 run_bitmap_tests.sh 范式）与日志归档。验证：脚本一键复跑全部用例通过

## 5. 集成收尾

- [ ] 5.1 spec 场景↔用例覆盖对照核查，全量回归复跑，`doc/design/StreamLifo.md` 与最终代码同步更新。验证：`openspec validate ram-lifo` 通过，全部 spec 场景有对应用例且通过