#!/bin/bash
# 逐 testcase 独立 sbt 进程运行 ByteWrrTest（隔离 Verilator FST 进程级全局状态，避免多仿真 SIGSEGV）
cd /Users/feng/Desktop/Code/SpinalHDL-LibTools || exit 1
SBT_JAR="/Users/feng/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
TESTFILE=src/test/scala/libext/streamExt/ByteWrrTest.scala
LOG=/tmp/bytewrr_run.log
: > "$LOG"
grep -oE 'test\("[^"]+"' "$TESTFILE" | sed 's/test("//; s/"$//' | while IFS= read -r name; do
  out=$(java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot "testOnly libext.streamExt.ByteWrrTest -- -z \"$name\"" 2>&1)
  if echo "$out" | grep -q "succeeded 1, failed 0"; then
    echo "PASS: $name" | tee -a "$LOG"
  else
    echo "FAIL: $name" | tee -a "$LOG"
    echo "$out" | grep -E "AssertionError|FAILED|SIGSEGV|\[ledger\]|\[score\]|\[fair\]|\[ratio\]|\[model\]|\[frag\]|\[out\]" | head -6 >> "$LOG"
  fi
done
echo "=== SUMMARY ===" | tee -a "$LOG"
echo "PASS=$(grep -c '^PASS' "$LOG") FAIL=$(grep -c '^FAIL' "$LOG")" | tee -a "$LOG"