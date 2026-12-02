name := "libTools"

version := "0.1"

scalaVersion := "2.11.12"

val spinalVersion = "1.11.0"

libraryDependencies ++= Seq(
  "com.github.spinalhdl" % "spinalhdl-core_2.11" % spinalVersion,
  "com.github.spinalhdl" % "spinalhdl-lib_2.11" % spinalVersion,
  "org.scalatest" %% "scalatest" % "3.0.8" % "test",
  compilerPlugin("com.github.spinalhdl" % "spinalhdl-idsl-plugin_2.11" % spinalVersion)
)

// SpinalSim 需 fork 独立 JVM 运行仿真（Verilator 后端要求，见 VerilatorBackend.checks）
Test / fork := true
Test / javaOptions += "-Xmx2g"

// Verilator 5.030 的 FST 波形写入器含进程级全局状态，同一 JVM 内多次 doSim 会在
// VerilatedFst::addModel 累积损坏导致 SIGSEGV；故每个 testcase 独立子进程运行，隔离原生状态。
// 禁并行：SubProcess 只保证进程隔离不保证串行；并发会使 X 态测试的「全局最新 VCD」扫描跨例串扰、
// 同名 workspace _N 后缀分配非原子（审查 Important 2）。
Test / parallelExecution := false
Test / testGrouping := (Test / definedTests).value.map { test =>
  Tests.Group(test.name, Seq(test), Tests.SubProcess(ForkOptions().withRunJVMOptions(Vector("-Xmx2g"))))
}