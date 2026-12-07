#!/usr/bin/env bash
# Run the 10-replication experiments for all three corridors, one after the other:
#   US-101 Donald Doyle, US-101 Redwood Creek, I-210 W Pasadena (micro, mixed, meso each).
# Results go to log/simulation/pads_reps/<corridor>/ (ReplicationRun.scala).
# Each runMain is a separate JVM (build.sbt: fork := true); sbt stops at the first failure.
#
#   > bash run_all_reps.sh
#
# The console output is also written to log/simulation/pads_reps/run_all_<date-time>.log

cd "$(dirname "$0")" || exit 1
LOG="log/simulation/pads_reps/run_all_$(date +%Y%m%d_%H%M).log"
PKG="scalation.simulation.process.model.calroute101"

echo "start  $(date)" | tee "$LOG"
sbt compile \
    "runMain $PKG.repsDonaldDoyle" \
    "runMain $PKG.repsRedwood" \
    "runMain $PKG.repsI210W" 2>&1 | tee -a "$LOG"
status=${PIPESTATUS[0]}
echo "finish $(date)  sbt exit code $status" | tee -a "$LOG"
exit $status
