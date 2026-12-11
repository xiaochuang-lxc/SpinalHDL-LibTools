#!/bin/zsh
# StreamLifo 逐例隔离回归（§16 FST 崩溃隔离）：run_lifo_tests.sh [smoke|nightly|full|<模式名> 用例名...]
cd "$(dirname "$0")"
SBT_JAR="$HOME/Library/Application Support/JetBrains/IdeaIC2024.2/plugins/Scala/launcher/sbt-launch.jar"
MODE="${1:-smoke}"
shift 2>/dev/null
case "$MODE" in
  smoke)   CASES=("T-D0 smoke 基本LIFO" "T-D1 满空边界当拍反压" "T-D2 occ1同拍槽复用旧值弹出" "T-D4 在途窗口定向S2S3S4" "T-R1 约束随机soak seed=1") ;;
  nightly) CASES=("T-D3 中间水位同拍与边界判定表" "T-D5 稳态吞吐零气泡" "T-D6 中途复位废弃在途" "T-D7 生成产物readFirst形态" "T-C1 角配置 depth2 N2" "T-C1 角配置 depth8 N3" "T-C1 角配置 depth8 N4" "T-C1 角配置 depth16 N2" "T-N1 非法参数elaboration拒绝" "T-R1 约束随机soak seed=2" "T-R1 约束随机soak seed=3" "T-R1 约束随机soak seed=4" "T-R1 约束随机soak seed=5" "T-R1 约束随机soak seed=6" "T-R1 约束随机soak seed=7" "T-R1 约束随机soak seed=8") ;;
  full)    CASES=("T-D0 smoke 基本LIFO" "T-D1 满空边界当拍反压" "T-D2 occ1同拍槽复用旧值弹出" "T-D3 中间水位同拍与边界判定表" "T-D4 在途窗口定向S2S3S4" "T-D5 稳态吞吐零气泡" "T-D6 中途复位废弃在途" "T-D7 生成产物readFirst形态" "T-R1 约束随机soak seed=1" "T-R1 约束随机soak seed=2" "T-R1 约束随机soak seed=3" "T-R1 约束随机soak seed=4" "T-R1 约束随机soak seed=5" "T-R1 约束随机soak seed=6" "T-R1 约束随机soak seed=7" "T-R1 约束随机soak seed=8" "T-C1 角配置 depth2 N2" "T-C1 角配置 depth8 N3" "T-C1 角配置 depth8 N4" "T-C1 角配置 depth16 N2" "T-N1 非法参数elaboration拒绝" "T-O1 X态观测iverilog") ;;
  all)     CASES=("$@"); MODE=custom ;;
  *)       CASES=("$@"); MODE=custom ;;
esac
mkdir -p simWorkspace/logs
SUMMARY=""
for c in "${CASES[@]}"; do
  LOG="simWorkspace/logs/runner_$(echo "$c" | tr ' ' '_').log"
  java -Xms512m -Xmx2g -classpath "$SBT_JAR" xsbt.boot.Boot "testOnly libext.fifo.StreamLifoTest -- -z \"$c\"" > "$LOG" 2>&1
  RC=$?
  if grep -q "All tests passed" "$LOG"; then R=PASS; elif grep -q "TESTS FAILED" "$LOG"; then R=FAIL; else R="ERROR($RC)"; fi
  echo "[$R] $c  -> $LOG"
  SUMMARY="$SUMMARY$R $c\n"
done
print -r -- "$SUMMARY"
