#!/usr/bin/env bash
# Builds each CPU version for a Lattice ECP5 (LFE5U-25F, speed grade 6) and reports
# its maximum clock and size. Placement is partly random, so each version is placed
# eight times: compare medians, not single runs. SEEDS="1 2 3" is quicker, JOBS says how many run at once.
#
#   sbt "runMain riscv.GenerateTimingVariants" && scripts/timing.sh
#
# To build only some versions, name them: scripts/timing.sh seven-stage
# For a larger ECP5: DEVICE=85k ROUTE=no scripts/timing.sh medium-out-of-order
# (that one is too full to wire, so its clock is only the estimate after placement)
# Needs yosys and nextpnr-ecp5. Logs, with the slowest paths, stay in build/timing.
set -euo pipefail
cd "$(dirname "$0")/../build/timing"
[ $# -gt 0 ] || set -- */
seeds="${SEEDS:-1 2 3 4 5 6 7 8}"
at_once="${JOBS:-$(nproc)}"

synthesise() {
  # Inside the folder, because the Verilog names its RAM contents by relative path.
  (cd "$1" && yosys -q -l yosys.log -p "read_verilog Soc.v; synth_ecp5 -top Soc -json soc.json; tee -o stat.txt stat")
}

place() {
  nextpnr-ecp5 "--${DEVICE:-25k}" --package CABGA381 --speed 6 --json "$1/soc.json" --lpf-allow-unconstrained \
    --freq 100 --timing-allow-fail $([ "${ROUTE:-yes}" = yes ] || echo --no-route) --seed "$2" --report "$1/report$2.json" >"$1/nextpnr$2.log" 2>&1
}

export -f synthesise place
# xargs fails if any of its jobs does, and with `set -e` so does this script.
for v in "$@"; do echo "${v%/}"; done | xargs -P "$at_once" -I{} bash -c 'synthesise {}'
for v in "$@"; do for s in $seeds; do echo "${v%/} $s"; done; done | xargs -P "$at_once" -L1 bash -c 'place "$1" "$2"' _

python3 - "$@" <<'PY'
import glob, json, statistics, sys
print(f"{'version':<18}{'median MHz':>11}{'  each run':<26}{'LUTs':>7}{'FFs':>7}{'BRAM':>6}{'DSP':>5}")
for folder in (a.rstrip('/') for a in sys.argv[1:]):
    reports = [json.load(open(f)) for f in sorted(glob.glob(f"{folder}/report*.json"))]
    speeds = [max(clock["achieved"] for clock in r["fmax"].values()) for r in reports]
    used = {k: v["used"] for k, v in reports[0]["utilization"].items()}
    print(f"{folder:<18}{statistics.median(speeds):>11.1f}  {', '.join(f'{s:.1f}' for s in speeds):<24}"
          f"{used.get('TRELLIS_COMB', 0):>7}{used.get('TRELLIS_FF', 0):>7}{used.get('DP16KD', 0):>6}{used.get('MULT18X18D', 0):>5}")
PY
