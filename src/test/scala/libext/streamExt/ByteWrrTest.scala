package libext.streamExt

import org.scalatest.funsuite.AnyFunSuite
import spinal.core.sim._

/**
 * 字节粒度 WRR 调度器测试套件（doc/byte_wrr.md + ByteWrr.scala）
 *
 * 覆盖 4 变体：Stream/Fragment × pipe{off,on}。验证手段：
 *  - 白盒逐拍账本比对（credit/has_credit/round_loaded/need_refill/eligible + 范围不变式 + 单拍脉冲）
 *  - 黑盒 per-port 保序/完整性记分板、加权字节公平性、Fragment 整包锁定、输出反压稳定性
 *
 * testcase 编号对应拆解清单 T1-T14。
 */
class ByteWrrTest extends AnyFunSuite {

  /*** 配置与编译产物（lazy val：每 testcase 独立进程仅编译所需 DUT，复用 Verilator 缓存） ***/
  private val stdCfg      = ByteWrrConfig(4, 4096, 256)                 // 标准 4 通道
  private val stdCfgPiped = ByteWrrConfig(4, 4096, 256, m2sPipe = true, s2mPipe = true)
  private val twoCfg      = ByteWrrConfig(2, 512, 256)                  // 双通道（交替/配比检查）
  private val msbCfg      = ByteWrrConfig(4, 255, 255)                  // qMax=2^8-1（MSB 零扩展边界）

  private lazy val stdStream      = SimConfig.withFstWave.compile(new StreamByteWrrSimEnv(stdCfg))
  private lazy val stdStreamPiped = SimConfig.withFstWave.compile(new StreamByteWrrSimEnv(stdCfgPiped))
  private lazy val stdFrag        = SimConfig.withFstWave.compile(new StreamFragmentByteWrrSimEnv(stdCfg))
  private lazy val stdFragPiped   = SimConfig.withFstWave.compile(new StreamFragmentByteWrrSimEnv(stdCfgPiped))
  private lazy val twoStream      = SimConfig.withFstWave.compile(new StreamByteWrrSimEnv(twoCfg))
  private lazy val twoFrag        = SimConfig.withFstWave.compile(new StreamFragmentByteWrrSimEnv(twoCfg))
  private lazy val msbStream      = SimConfig.withFstWave.compile(new StreamByteWrrSimEnv(msbCfg))
  private lazy val msbFrag        = SimConfig.withFstWave.compile(new StreamFragmentByteWrrSimEnv(msbCfg))

  /*** 通用激励工具 ***/
  // 向某端口入队 n 个随机长度包（seq 递增），返回起始 seq
  private def fillRandom(dut: StreamByteWrrSimEnv, port: Int, n: Int, startSeq: Int, maxLen: Int): Unit = {
    for (k <- 0 until n) dut.pushPacket(port, startSeq + k, 1 + simRandom.nextInt(maxLen))
  }
  private def fillRandomFrag(dut: StreamFragmentByteWrrSimEnv, port: Int, n: Int, startSeq: Int, maxLen: Int, maxBeats: Int): Unit = {
    for (k <- 0 until n) dut.pushPacket(port, startSeq + k, 1 + simRandom.nextInt(maxLen), 1 + simRandom.nextInt(maxBeats))
  }
  // 定长包入队（公平性稳态窗口测量用）
  private def fillFixed(dut: StreamByteWrrSimEnv, port: Int, n: Int, len: Int): Unit =
    for (k <- 0 until n) dut.pushPacket(port, k, len)
  private def fillFixedFrag(dut: StreamFragmentByteWrrSimEnv, port: Int, n: Int, len: Int, beats: Int): Unit =
    for (k <- 0 until n) dut.pushPacket(port, k, len, beats)

  // =====================================================================
  // T1 复位初值：credit=0 / has_credit=F / round_loaded=F；无 valid 时 need_refill=0、eligible 全 1
  // =====================================================================
  test("T1 Stream 复位初值") {
    stdStream.doSim { dut =>
      dut.initLog("T1_Stream")
      dut.clockDomain.forkStimulus(10)
      dut.init()
      dut.clockDomain.waitSampling(20)
      dut.checkResetState()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T1 Fragment 复位初值") {
    stdFrag.doSim { dut =>
      dut.initLog("T1_Fragment")
      dut.clockDomain.forkStimulus(10)
      dut.init()
      dut.clockDomain.waitSampling(20)
      dut.checkResetState()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T2 单端口独占：独占总带宽；空闲端口 credit 被 min(credit,0) 钳位（账本模型逐拍覆盖）
  // =====================================================================
  test("T2 Stream 单端口独占") {
    stdStream.doSim { dut =>
      dut.boot("T2_Stream")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      fillRandom(dut, 0, 300, 0, 256) // 仅 port0 供数
      dut.waitCycles(3000)
      dut.checkAllConsumed()
      dut.checkOnlyPortActive(0)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T2 Fragment 单端口独占") {
    stdFrag.doSim { dut =>
      dut.boot("T2_Fragment")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      fillRandomFrag(dut, 0, 200, 0, 256, 4)
      dut.waitCycles(6000)
      dut.checkAllConsumed()
      dut.checkOnlyPortActive(0)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T3 等权交替：双通道等 Q 等长饱和（Stream 无 pipe）→ 输出严格交替
  // =====================================================================
  test("T3 Stream 双通道等权严格交替") {
    twoStream.doSim { dut =>
      dut.boot("T3_Stream")
      dut.setCfg(0, 256); dut.setCfg(1, 256)
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (k <- 0 until 400) { dut.pushPacket(0, k, 128); dut.pushPacket(1, k, 128) }
      dut.waitCycles(2000)
      dut.checkAllConsumed()
      dut.checkAlternation()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T14 2:1 字节配比、最大/最小包长、满压力：port0 打最大包(256B)、port1 打最小包(1B)，
  //     Q=512:256=2:1，两通道均饱和；稳态窗口内输出字节配比≈2:1。
  //     要点：port1 单包字节极小，须备远多于 port0 的包数，保证测量窗口内两路始终背压（不提前耗尽）。
  // =====================================================================
  test("T14 Stream 2:1 最大/最小包长满压力字节配比") {
    twoStream.doSim { dut =>
      dut.boot("T14_Stream")
      dut.setCfg(0, 512); dut.setCfg(1, 256) // 字节配额 2:1
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f // 满压力、无反压
      for (k <- 0 until 400) dut.pushPacket(0, k, 256)   // port0 最大包
      for (k <- 0 until 40000) dut.pushPacket(1, k, 1)  // port1 最小包（备足量保持背压）
      // 稳态窗口≈116 轮（每轮 port0 发 2 包/port1 发 256 包），两路均未耗尽
      dut.waitCycles(30000)
      dut.checkByteRatio(0, 1, 2.0, 0.02)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T14 Fragment 2:1 最大/最小包长满压力字节配比") {
    twoFrag.doSim { dut =>
      dut.boot("T14_Fragment")
      dut.setCfg(0, 512); dut.setCfg(1, 256)
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (k <- 0 until 400) dut.pushPacket(0, k, 256, 1)   // 最大包单分片
      for (k <- 0 until 40000) dut.pushPacket(1, k, 1, 1)  // 最小包单分片
      dut.waitCycles(30000)
      dut.checkByteRatio(0, 1, 2.0, 0.02)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T4 加权字节比例：Q=[1024,512,256,256]，定长包 L=64，满压力稳态窗口测字节份额≈Q 比例。
  //     要点：须在端口始终背压的稳态窗口测量（不要求全消费）；若全部消费则每端口输出字节=输入字节，与 Q 无关。
  //     各端口备足量包（port0=6000/port1=4000/port2=port3=2500），窗口内均未耗尽。
  // =====================================================================
  test("T4 Stream 加权字节公平") {
    stdStream.doSim { dut =>
      dut.boot("T4_Stream")
      val q = Array(1024, 512, 256, 256); val cnt = Array(6000, 4000, 2500, 2500)
      for (i <- 0 until 4) dut.setCfg(i, q(i))
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (i <- 0 until 4) fillFixed(dut, i, cnt(i), 64)
      dut.waitCycles(6000) // ≈180 轮，port0 服务≈2880<6000，各端口仍背压
      dut.checkFairness(0.05)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T4 StreamPiped 加权字节公平") {
    stdStreamPiped.doSim { dut =>
      dut.boot("T4_StreamPiped")
      val q = Array(1024, 512, 256, 256); val cnt = Array(6000, 4000, 2500, 2500)
      for (i <- 0 until 4) dut.setCfg(i, q(i))
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (i <- 0 until 4) fillFixed(dut, i, cnt(i), 64)
      dut.waitCycles(8000) // pipe 增加延迟，窗口略长；port0 服务≈3840<6000
      dut.checkFairness(0.05)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T4 Fragment 加权字节公平") {
    stdFrag.doSim { dut =>
      dut.boot("T4_Fragment")
      val q = Array(1024, 512, 256, 256); val cnt = Array(6000, 4000, 2500, 2500)
      for (i <- 0 until 4) dut.setCfg(i, q(i))
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (i <- 0 until 4) fillFixedFrag(dut, i, cnt(i), 64, 2)
      dut.waitCycles(12000) // 2 拍/包，≈184 轮，port0 服务≈2944<6000
      dut.checkFairness(0.05)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T4 FragmentPiped 加权字节公平") {
    stdFragPiped.doSim { dut =>
      dut.boot("T4_FragmentPiped")
      val q = Array(1024, 512, 256, 256); val cnt = Array(6000, 4000, 2500, 2500)
      for (i <- 0 until 4) dut.setCfg(i, q(i))
      dut.driveFactor = 1.0f; dut.readyFactor = 1.0f
      for (i <- 0 until 4) fillFixedFrag(dut, i, cnt(i), 64, 2)
      dut.waitCycles(15000) // ≈230 轮，port0 服务≈3680<6000
      dut.checkFairness(0.05)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T5 长度边界 + Q=MAX：length=1 与 length=MAX_PACKET，cfg=maxPacket（Q 下限）
  // =====================================================================
  test("T5 Stream 长度边界与 Q=MAX") {
    stdStream.doSim { dut =>
      dut.boot("T5_Stream")
      for (i <- 0 until 4) dut.setCfg(i, 256) // Q=MAX_PACKET_BYTES
      for (i <- 0 until 4) {
        for (k <- 0 until 100) {
          dut.pushPacket(i, 2 * k, 1)       // 最小包
          dut.pushPacket(i, 2 * k + 1, 256) // 最大包
        }
      }
      dut.waitCycles(4000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T5 Fragment 长度边界与 Q=MAX") {
    stdFrag.doSim { dut =>
      dut.boot("T5_Fragment")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      for (i <- 0 until 4) {
        for (k <- 0 until 60) {
          dut.pushPacket(i, 2 * k, 1, 1)
          dut.pushPacket(i, 2 * k + 1, 256, 4)
        }
      }
      dut.waitCycles(8000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T6 MSB 零扩展边界：qMax=255=2^8-1，cfg MSB=1，验证 UInt→SInt resize 不误判负
  // =====================================================================
  test("T6 Stream qMax=2^m-1 零扩展") {
    msbStream.doSim { dut =>
      dut.boot("T6_Stream")
      for (i <- 0 until 4) dut.setCfg(i, 255)
      for (i <- 0 until 4) fillRandom(dut, i, 300, 0, 255)
      dut.waitCycles(5000)
      dut.checkAllConsumed()
      dut.checkFairness(0.05) // 等 Q → 等份额
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T6 Fragment qMax=2^m-1 零扩展") {
    msbFrag.doSim { dut =>
      dut.boot("T6_Fragment")
      for (i <- 0 until 4) dut.setCfg(i, 255)
      for (i <- 0 until 4) fillRandomFrag(dut, i, 200, 0, 255, 3)
      dut.waitCycles(9000)
      dut.checkAllConsumed()
      dut.checkFairness(0.05)
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T7 负债下界：定向构造 credit=1 后发 MAX 包 → credit=-255（范围不变式由模型逐拍断言）
  // =====================================================================
  test("T7 Stream 负债下界定向序列") {
    stdStream.doSim { dut =>
      dut.boot("T7_Stream")
      dut.setCfg(0, 256)
      // len=255 → credit=0+256-255=1；随后 len=256 → credit=1-256=-255（>= -MAX）
      dut.pushPacket(0, 0, 255)
      for (k <- 1 until 200) dut.pushPacket(0, k, 256)
      dut.waitCycles(2000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T9 反压来源锁定：低 ready 概率，SimStreamAssert 校验输出 valid/payload 保持不切换
  // =====================================================================
  test("T9 StreamPiped 反压来源锁定") {
    stdStreamPiped.doSim { dut =>
      dut.boot("T9_StreamPiped")
      for (i <- 0 until 4) dut.setCfg(i, 512)
      dut.readyFactor = 0.3f
      for (i <- 0 until 4) fillRandom(dut, i, 200, 0, 256)
      dut.waitCycles(8000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T9 FragmentPiped 反压来源锁定") {
    stdFragPiped.doSim { dut =>
      dut.boot("T9_FragmentPiped")
      for (i <- 0 until 4) dut.setCfg(i, 512)
      dut.readyFactor = 0.3f
      for (i <- 0 until 4) fillRandomFrag(dut, i, 150, 0, 256, 4)
      dut.waitCycles(15000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T10 运行中改 cfg：反压期间动态更新 Q，账本模型逐拍验证「下次领取用新值」
  // =====================================================================
  test("T10 Stream 运行中动态 cfg") {
    stdStream.doSim { dut =>
      dut.boot("T10_Stream")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      dut.readyFactor = 0.5f
      for (i <- 0 until 4) fillRandom(dut, i, 400, 0, 256)
      fork {
        while (true) {
          dut.waitCycles(20 + simRandom.nextInt(60))
          val i = simRandom.nextInt(4)
          dut.setCfg(i, 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(9000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T10 Fragment 运行中动态 cfg") {
    stdFrag.doSim { dut =>
      dut.boot("T10_Fragment")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      dut.readyFactor = 0.5f
      for (i <- 0 until 4) fillRandomFrag(dut, i, 250, 0, 256, 3)
      fork {
        while (true) {
          dut.waitCycles(20 + simRandom.nextInt(60))
          val i = simRandom.nextInt(4)
          dut.setCfg(i, 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(15000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T11 Fragment 尾拍采样：非尾拍 length=0（垃圾），仅尾拍结算扣费、round_loaded 尾拍置位
  //     （驱动非尾拍填 0，账本模型 fire=lastFire 逐拍验证；多拍包定向）
  // =====================================================================
  test("T11 Fragment 尾拍采样定向") {
    stdFrag.doSim { dut =>
      dut.boot("T11_Fragment")
      for (i <- 0 until 4) dut.setCfg(i, 256)
      for (i <- 0 until 4) {
        for (k <- 0 until 80) dut.pushPacket(i, k, 256, 5) // 5 拍包，length 仅尾拍有效
      }
      dut.waitCycles(10000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T12 Fragment 包中途反压：低 ready + 长包，包内 valid 保持、整包不交织（输出监视覆盖）
  // =====================================================================
  test("T12 FragmentPiped 包中途反压") {
    stdFragPiped.doSim { dut =>
      dut.boot("T12_FragmentPiped")
      for (i <- 0 until 4) dut.setCfg(i, 512)
      dut.readyFactor = 0.25f
      for (i <- 0 until 4) {
        for (k <- 0 until 100) dut.pushPacket(i, k, 256, 8) // 8 拍长包
      }
      dut.waitCycles(20000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  // =====================================================================
  // T13 随机压力：随机长度/valid 间隙/ready 反压/动态 cfg，全检查长跑（含 T8 单拍脉冲）
  // =====================================================================
  test("T13 Stream 随机压力") {
    stdStream.doSim { dut =>
      dut.boot("T13_Stream")
      dut.driveFactor = 0.7f; dut.readyFactor = 0.6f
      for (i <- 0 until 4) fillRandom(dut, i, 500, 0, 256)
      fork {
        while (true) {
          dut.waitCycles(10 + simRandom.nextInt(80))
          dut.setCfg(simRandom.nextInt(4), 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(12000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T13 StreamPiped 随机压力") {
    stdStreamPiped.doSim { dut =>
      dut.boot("T13_StreamPiped")
      dut.driveFactor = 0.7f; dut.readyFactor = 0.6f
      for (i <- 0 until 4) fillRandom(dut, i, 500, 0, 256)
      fork {
        while (true) {
          dut.waitCycles(10 + simRandom.nextInt(80))
          dut.setCfg(simRandom.nextInt(4), 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(14000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T13 Fragment 随机压力") {
    stdFrag.doSim { dut =>
      dut.boot("T13_Fragment")
      dut.driveFactor = 0.7f; dut.readyFactor = 0.6f
      for (i <- 0 until 4) fillRandomFrag(dut, i, 350, 0, 256, 5)
      fork {
        while (true) {
          dut.waitCycles(10 + simRandom.nextInt(80))
          dut.setCfg(simRandom.nextInt(4), 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(20000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }

  test("T13 FragmentPiped 随机压力") {
    stdFragPiped.doSim { dut =>
      dut.boot("T13_FragmentPiped")
      dut.driveFactor = 0.7f; dut.readyFactor = 0.6f
      for (i <- 0 until 4) fillRandomFrag(dut, i, 350, 0, 256, 5)
      fork {
        while (true) {
          dut.waitCycles(10 + simRandom.nextInt(80))
          dut.setCfg(simRandom.nextInt(4), 256 + simRandom.nextInt(4096 - 256 + 1))
        }
      }
      dut.waitCycles(24000)
      dut.checkAllConsumed()
      dut.logSummary()
      dut.finishLog()
      simSuccess()
    }
  }
}