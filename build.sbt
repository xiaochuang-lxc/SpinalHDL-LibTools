name := "libTools"

version := "0.1"

// 版本栈对齐 SpinalHDL-TB（third_party/SpinalHDL-TB，dev@0b135ce）：Scala 2.13.16 / SpinalHDL 1.15.0 / sbt 1.5.8
scalaVersion := "2.13.16"

val spinalVersion = "1.15.0"

// SpinalHDL-TB 验证库（vsc 约束随机/覆盖率等）以 git submodule 源码引用（spinal-dv skill §T1 硬性规则，相对路径）
lazy val spinalHdlTb = RootProject(file("third_party/SpinalHDL-TB"))

lazy val root = (project in file(".")).dependsOn(spinalHdlTb)

libraryDependencies ++= Seq(
  "com.github.spinalhdl" % "spinalhdl-core_2.13" % spinalVersion,
  "com.github.spinalhdl" % "spinalhdl-lib_2.13" % spinalVersion,
  "org.scalatest" %% "scalatest" % "3.2.19" % "test",
  compilerPlugin("com.github.spinalhdl" % "spinalhdl-idsl-plugin_2.13" % spinalVersion)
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