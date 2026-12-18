#!/bin/bash
# Run a binary on a prebuilt VME simv (sims/vcs: make CONFIG=...) with
# +opu_trace=1, keeping the OuterProductSequencer's per-cycle state (OPS: lines)
# as ops.txt:
#   cycle mm zero mvin scale fire raw mrf_war fp8 rvs1_nr rvs2_nr tadd
#   CONFIG=VMEV128D64MxScaleShuttleConfig ./opu-trace.sh bin.riscv
# -> $RUNS/<binary>/{sim.log (stdout), sim.err (non-trace stderr), ops.txt}
# (RUNS defaults to ./runs; CHIPYARD to this checkout's superproject)
HERE=$(cd "$(dirname "$0")" && pwd)
CHIPYARD=${CHIPYARD:-$(git -C "$HERE" rev-parse --show-superproject-working-tree)}
CONFIG=${CONFIG:-VMEV128D64MxScaleShuttleConfig}
SIMV=$CHIPYARD/sims/vcs/simv-chipyard.harness-$CONFIG
DRAMSIM_INI=$CHIPYARD/generators/testchipip/src/main/resources/dramsim2_ini
TIMEOUT=${TIMEOUT:-50000000}
SEED=${SEED:-1}
RUNS=$(realpath -m "${RUNS:-runs}")
bin=$(realpath "$1"); name=$(basename "$1" .riscv)
dir=$RUNS/$name
mkdir -p "$dir"
cd "$dir" && "$SIMV" +permissive +dramsim +dramsim_ini_dir=$DRAMSIM_INI +max-cycles=$TIMEOUT \
    +ntb_random_seed=$SEED +verbose +opu_trace=1 +loadmem="$bin" +permissive-off "$bin" \
    < /dev/null 2> >(awk '
      $1 == "OPS:" {
        gsub(/= +/, "=")
        for (i = 2; i <= NF; i++) { split($i, kv, "="); v[kv[1]] = kv[2] }
        print v["c"], v["mm"], v["zero"], v["mvin"], v["scale"], v["fire"], v["raw"], v["mrf_war"], v["fp8"], v["rvs1_nr"], v["rvs2_nr"], (("tadd" in v) ? v["tadd"] : 0) > "ops.txt"
        next
      }
      $1 ~ /^[A-Z][A-Za-z0-9_-]*:$/ { next }
      { print > "sim.err" }') > sim.log
echo "$(date +%T) $name $CONFIG done: $(grep -cE 'FAILED|Assertion' sim.log) fails"
