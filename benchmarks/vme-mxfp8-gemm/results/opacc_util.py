#!/usr/bin/env python3
"""opacc utilization of vme-mxfp8-gemm's timed calls, from an opu-trace.sh run.

RUN_DIR/sim.log has the timed calls' mcycle windows (MXW fmt,variant,M,N,K,t0,t1)
and RUN_DIR/ops.txt a line per cycle the OuterProductSequencer holds an
instruction: cycle mm zero mvin scale fire raw mrf_war fp8 rvs1_nr rvs2_nr [tadd].

Every cycle of a window is one of:
  opacc        an sf.mm step issues into the array (mm && fire): one outer
               product of (DLEN/8)^2 MACs (OPU_PEAK; 64 at V128D64)
  vtscale      a vtscale element group issues (scale && fire)
  vtadd        a vtadd sub-tile issues (tadd && fire)
  wait_operand sf.mm held on an older vector write (RAW: its operand loads)
  wait_fp8     sf.mm held on an in-flight FP8 accumulation of the same entry
  wait_other   anything else the sequencer holds (VRF port, readout WAR, zero,
               held vtscale)
  empty        no OPU instruction (loads not yet followed by an sf.mm, readout,
               scalar loop)
temporal = opacc / cycles; MAC util = M*N*K / (OPU_PEAK * cycles).

  opacc_util.py RUN_DIR [--md out.md] [--csv out.csv]
"""
import argparse
import os
import re

import numpy as np

# MACs per opacc fire, (DLEN/8)^2: OPU_PEAK=256 for DLEN 128, 1024 for DLEN 256
PEAK = int(os.environ.get("OPU_PEAK", 64))
WIN = re.compile(r"MXW ([^,]+),([^,]+),(\d+),(\d+),(\d+),(\d+),(\d+)")
CATS = ["opacc", "vtscale", "vtadd", "wait_operand", "wait_fp8", "wait_other", "empty"]


def load(d):
    log = open(os.path.join(d, "sim.log"), errors="ignore").read()
    hashes = dict(((m[0], m[1], m[2], m[3], m[4]), m[5]) for m in
                  re.findall(r"MXGEMM (\S+) (\S+) (\d+) (\d+) (\d+) cycles=\d+ \S+ hash=(\w+)", log))
    # (keep whole lines only: a live trace can hold a line cut by a concurrent write)
    with open(os.path.join(d, "ops.txt"), errors="ignore") as f:
        rows = [l.split() for l in f]
    width = max((len(r) for r in rows), default=11)
    ops = np.array([r for r in rows if len(r) == width and all(x.isdigit() for x in r)], dtype=np.int64).reshape(-1, width)
    cyc = ops[:, 0]
    rows = []
    for fmt, var, M, N, K, t0, t1 in WIN.findall(log):
        M, N, K, t0, t1 = map(int, (M, N, K, t0, t1))
        w = ops[np.searchsorted(cyc, t0):np.searchsorted(cyc, t1)]
        mm, zero, mvin, scale, fire, raw, war, fp8, nr1, nr2 = (w[:, i] for i in range(1, 11))
        tadd = w[:, 11] if w.shape[1] > 11 else np.zeros_like(mm)
        held_mm = (mm == 1) & (fire == 0)
        r = dict(fmt=fmt, variant=var, M=M, N=N, K=K, cycles=t1 - t0,
                 opacc=int(np.sum((mm == 1) & (fire == 1))),
                 vtscale=int(np.sum((scale == 1) & (fire == 1))),
                 vtadd=int(np.sum((tadd == 1) & (fire == 1))),
                 wait_operand=int(np.sum(held_mm & (raw == 1))),
                 wait_fp8=int(np.sum(held_mm & (raw == 0) & (fp8 == 1))))
        r["wait_other"] = len(w) - r["opacc"] - r["vtscale"] - r["vtadd"] - r["wait_operand"] - r["wait_fp8"]
        r["empty"] = r["cycles"] - len(w)
        r["macs"] = M * N * K
        r["temporal"] = r["opacc"] / r["cycles"]
        r["mac_util"] = r["macs"] / (PEAK * r["cycles"])
        r["hash"] = hashes.get((fmt, var, str(M), str(N), str(K)), "?")
        rows.append(r)
    return rows


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("run")
    ap.add_argument("--md")
    ap.add_argument("--csv")
    a = ap.parse_args()
    rows = load(a.run)
    hdr = ["format", "kernel", "M×N×K", "cycles", "opacc %", "vtscale %", "vtadd %", "wait operand %", "wait fp8 %",
           "wait other %", "empty %", "MAC util %", "MAC/cycle"]
    out = ["| " + " | ".join(hdr) + " |", "|" + "---|" * len(hdr)]
    for r in rows:
        c = r["cycles"]
        out.append("| " + " | ".join([r["fmt"], r["variant"], f'{r["M"]}×{r["N"]}×{r["K"]}', f"{c:,}"] +
                                     [f"{100 * r[k] / c:.1f}" for k in CATS] +
                                     [f'{100 * r["mac_util"]:.1f}', f'{r["macs"] / c:.1f}']) + " |")
    text = "\n".join(out)
    print(text)
    if a.md:
        open(a.md, "w").write(text + "\n")
    if a.csv:
        keys = ["fmt", "variant", "M", "N", "K", "cycles"] + CATS + ["macs", "temporal", "mac_util", "hash"]
        with open(a.csv, "w") as f:
            f.write(",".join(keys) + "\n")
            for r in rows:
                f.write(",".join(f"{r[k]:.4f}" if isinstance(r[k], float) else str(r[k]) for k in keys) + "\n")


if __name__ == "__main__":
    main()
