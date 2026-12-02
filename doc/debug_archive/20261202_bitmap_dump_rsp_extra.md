# 20261202 BitMap dump 响应多一笔（1025）

- **日期**：2026-12-02
- **模块**：libext.bitmap.BitMap（DV 侧 IcarusBackendSpikeTest/BitMapTest，dump static hit miss in-order 用例）
- **失败现象**：`[FAIL] dump 响应数应==1024（同序无丢）, got 1025`，Simulation failed at time=44880。
- **波形证据**（VCD 直接 awk 提取，真实运行输出）：
  - FST/VCD 路径：`simWorkspace/BitMapSimEnv/test/wave.vcd`（Icarus vvp 生成，2026-12-02 23:36）
  - 程序：
    ```bash
    awk '/^#/{t=substr($0,2)+0} /^[01][<;6]$/{c=substr($0,2); if(t>=13800 && t<=15200){v=substr($0,1,1); if(c=="<")print t" dump_valid="v; if(c==";")print t" dump_ready="v; if(c=="6")print t" dumpRsp_valid="v}} /^b.* :$/{if(t>=13800 && t<=15200)print t" dump_payload="substr($0,2,length($0)-3)}' simWorkspace/BitMapSimEnv/test/wave.vcd
    ```
  - 关键真实输出（尾段）：
    ```
    14150 dump_payload=1111111111   ← 末笔查询 1023 写入
    14170 dump_ready=0
    14170 dump_valid=0              ← valid 迟至 14170 才拉低
    14200 dumpRsp_valid=0
    ```
  - 判读：posedge 在整十时刻（spike 波形已标定：写@T 采样@T+10）。payload=1023 在 [14150,14170) 保持 valid=true，**14160 与 14170 两个沿均被采样**→末笔重复 fire→1025 笔响应。
- **根因归属**：自研 **test 侧驱动**（非 lib、非 DE RTL）。dump 驱动在 `waitSamplingWhere(ready)` 返回（即 fire 沿 E）后多写了一个 `waitSampling()` 再拉低 valid——deassert 写入发生在 E+10，晚于 E+10 沿采样，导致末笔在 E 与 E+10 各 fire 一次。DUT 行为正确（每 fire 必有一响应）。
- **改动类型**：DV（test 侧修复，直接执行；无 DE 改动）
- **文件+行号+前后片段**：`src/test/scala/libext/bitmap/BitMapTest.scala`（两处 dump 驱动尾部）
  - 前：
    ```scala
    dut.clockDomain.waitSamplingWhere(dut.io.dump.ready.toBoolean)
    }
    dut.clockDomain.waitSampling()
    dut.io.dump.valid #= false
    ```
  - 后：
    ```scala
    dut.clockDomain.waitSamplingWhere(dut.io.dump.ready.toBoolean)
    }
    dut.io.dump.valid #= false // waitSamplingWhere 返回即 fire 沿，立即拉低；再 waitSampling 会多采一笔
    ```
  - 对照：`runCreditLoop`/`sendCmpl` 尾部**需要**隔一拍拉低（最后一笔写入后尚未到采样沿），两种尾态不可混淆——判据：拉低前最后一笔是否已被采样沿采过。
- **DE 用户决策结果**：N/A（纯 DV 修复，无 DE 提案）
- **改后验证结果**：`dump static hit miss in-order` PASS（1024 响应逐位值校验全对）；`dump mixed traffic no loss` PASS（2048 查询无丢、无虚假 1、avail 保序 1024）。