#!/bin/bash
# BitMap 逐例隔离集成回归（Icarus 后端；仿 run_bytewrr_tests.sh）
# 每 testcase 独立 sbt 进程（testGrouping 已配 SubProcess，此处再逐例调用确保波形/原生状态隔离）
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools || exit 1
SBT_JAR="/Users/feng/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
LOG=/tmp/bitmap_run.log; : > "$LOG"

run_suite() {
  local suite="$1" testfile="$2"
  grep -oE 'test\("[^"]+"' "$testfile" | sed 's/test("//; s/"$//' | while IFS= read -r name; do
    out=$(java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot "testOnly $suite -- -z \"$name\"" 2>&1)
    if echo "$out" | grep -q "succeeded 1, failed 0"; then
      echo "PASS: $name" | tee -a "$LOG"
    else
      echo "FAIL: $name" | tee -a "$LOG"
      echo "$out" | grep -E "AssertionError|FAILED|SIGSEGV|Timeout" | head -6 >> "$LOG"
    fi
  done
}

run_suite libext.bitmap.IcarusBackendSpikeTest src/test/scala/libext/bitmap/IcarusBackendSpikeTest.scala
run_suite libext.bitmap.BitMapTest src/test/scala/libext/bitmap/BitMapTest.scala

echo "PASS=$(grep -c '^PASS' "$LOG") FAIL=$(grep -c '^FAIL' "$LOG")" | tee -a "$LOG"
[ "$(grep -c '^FAIL' "$LOG")" -eq 0 ]