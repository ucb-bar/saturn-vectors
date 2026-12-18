#!/usr/bin/env python3
"""Per-channel vs block scaling on the VME OPU: MAC utilization vs K at M = N = 4 TE,
and where each call's cycles go, from the CSVs in <cfg>/ (see README.md):

  mxfp8.csv     opacc_util.py on an opu-trace.sh run of vme-mxfp8-gemm built with
                -DVME_KSWEEP (fp8, mxfp8, mxfp8sw, mxfp8ta, ds8sw, ds8ta)
  qd8.csv       opu_util.py (zephyr-chipyard-sw tests/xnn-vme-ukernel) on an
                +opu_trace=1 run of XNNPACK's qd8-f32-qc8w-gemm-16x4v-minmax-vme at
                the same shapes; MR = TE (at TE > 16 built with XNN_VME_QD8_MAX_MR)
  qd8_mr16.csv  the same at MR = 16, as XNNPACK registers it (TE > 16 only)

MAC utilization = M*N*K / ((DLEN/8)^2 * cycles).

  python3 plot_qd8_vs_mxfp8.py [V128D64 | V256D128 | V256D64 | V512D256 | V512D128]
  -> <cfg>/qd8_vs_mxfp8.png
"""
import csv
import re
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Patch

HERE = Path(__file__).resolve().parent
SURFACE, INK, INK2, GRID = "#fcfcfb", "#0b0b0b", "#52514e", "#e4e3df"

CFG = sys.argv[1] if len(sys.argv) > 1 else "V128D64"
VLEN, DLEN = map(int, re.match(r"V(\d+)D(\d+)", CFG).groups())
MN = 4 * VLEN // 8  # M = N = 4 TE
PEAK = (DLEN // 8) ** 2


def rows(name):
    p = HERE / CFG / name
    return list(csv.DictReader(open(p))) if p.exists() else []


def load():
    """-> {series: {K: {cycles, opacc, scale, tadd, wait_operand, wait_other, empty, mac_util}}}"""
    out = {}
    for key, name in (("qd8", "qd8.csv"), ("qd8mr16", "qd8_mr16.csv")):
        for r in rows(name):
            if (int(r["m"]), int(r["n"])) != (MN, MN):
                continue
            out.setdefault(key, {})[int(r["kc"])] = dict(
                cycles=int(r["cycles"]), opacc=int(r["opacc"]), scale=0, tadd=0,
                wait_operand=int(r["wait_operand"]), wait_other=int(r["wait_other"]),
                empty=int(r["empty"]), mac_util=int(r["macs"]) / (PEAK * int(r["cycles"])))
    for r in rows("mxfp8.csv"):
        if (int(r["M"]), int(r["N"])) != (MN, MN):
            continue
        out.setdefault(f"{r['variant']}_l2", {})[int(r["K"])] = dict(
            cycles=int(r["cycles"]), opacc=int(r["opacc"]), scale=int(r["vtscale"]), tadd=int(r["vtadd"]),
            wait_operand=int(r["wait_operand"]), wait_other=int(r["wait_fp8"]) + int(r["wait_other"]),
            empty=int(r["empty"]), mac_util=int(r["macs"]) / (PEAK * int(r["cycles"])))
    return out


SERIES = {  # key -> (color, marker, linestyle, label); dataviz slots 1, 2, 3, 6, and the unscaled
    # kernel as a neutral reference line (DeepSeek modes are in the table and in plot_ds.py)
    "qd8": ("#2a78d6", "o", "-", "per-channel: qd8 int8, scales in the f32 epilogue (XNNPACK)"
            + (f", MR = TE = {VLEN // 8}" if VLEN > 128 else "")),
    "qd8mr16": ("#2a78d6", "o", "--", "per-channel qd8 at MR = 16, as XNNPACK registers it"),
    "mxfp8_l2": ("#eb6834", "s", "-", "block (MXFP8): FP8, e8m0 per 32 k via vtscale"),
    "mxfp8sw_l2": ("#1baf7a", "^", "-", "block (MXFP8), scaling in software on the vector unit"),
    "mxfp8ta_l2": ("#4a3aa7", "D", "-", "block (MXFP8), unscaled blocks folded in by vtadd"),
    "fp8_l2": ("#52514e", None, ":", "unscaled FP8, same kernel as MXFP8 (reference)"),
}
PARTS = [  # (key, label, color)
    ("opacc", "sf.mm firing (opacc)", "#2a78d6"),
    ("scale", "vtscale", "#1baf7a"),
    ("tadd", "vtadd", "#4a3aa7"),
    ("wait_operand", "sf.mm waiting on an operand", "#eda100"),
    ("wait_other", "sf.mm waiting, other (incl. FP8 accumulate)", "#e87ba4"),
    ("empty", "OPU empty (loads, readout, epilogue, loop)", "#c9c7c1"),
]


def style(ax, title):
    ax.set_facecolor(SURFACE)
    ax.set_title(title, color=INK, fontsize=10.5, loc="left")
    ax.set_xlabel("K (reduction depth)", color=INK2, fontsize=9)
    ax.tick_params(colors=INK2, labelsize=8.5)
    ax.grid(True, axis="y", color=GRID, linewidth=0.8)
    ax.set_axisbelow(True)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color(GRID)


def main():
    data = load()
    ks = sorted({k for s in data.values() for k in s})
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(11, 12), facecolor=SURFACE,
                                   gridspec_kw={"height_ratios": [1, 1.1]})
    for key, (color, mk, ls, label) in SERIES.items():
        s = data.get(key)
        if not s:
            continue
        kk = sorted(s)
        hollow = key == "qd8mr16"
        ax1.plot(kk, [100 * s[k]["mac_util"] for k in kk], color=color, marker=mk, linestyle=ls,
                 linewidth=1.5 if hollow else 2, markersize=6,
                 markerfacecolor=SURFACE if hollow else color, markeredgecolor=color if hollow else SURFACE,
                 markeredgewidth=1.5 if hollow else 1, label=label)
    ax1.set_xscale("log", base=2)
    ax1.set_xticks(ks)
    ax1.set_xticklabels([str(k) for k in ks])
    ax1.set_ylim(0, 100)
    ax1.set_ylabel(f"MAC utilization (% of {PEAK} MACs/cycle)", color=INK2, fontsize=9)
    style(ax1, f"MAC utilization, M = N = {MN}")
    ax1.grid(True, axis="x", color=GRID, linewidth=0.8)
    ax1.legend(loc="upper left", frameon=False, fontsize=8, labelcolor=INK)

    pair = [("qd8", "per-ch."), ("mxfp8_l2", "vtscale"), ("mxfp8sw_l2", "sw"), ("mxfp8ta_l2", "vtadd")]
    w = 0.2
    for i, (key, short) in enumerate(pair):
        s = data.get(key, {})
        xs = [j + (i - (len(pair) - 1) / 2) * (w + 0.02) for j, k in enumerate(ks) if k in s]
        kk = [k for k in ks if k in s]
        bottom = [0.0] * len(kk)
        for part, _, color in PARTS:
            vals = [100 * s[k][part] / s[k]["cycles"] for k in kk]
            ax2.bar(xs, vals, bottom=bottom, width=w, color=color, edgecolor=SURFACE, linewidth=0.8)
            bottom = [b + v for b, v in zip(bottom, vals)]
        for x in xs:
            ax2.text(x, 101.5, short, ha="center", fontsize=6.5, color=INK2, rotation=0)
    ax2.set_xticks(range(len(ks)))
    ax2.set_xticklabels([str(k) for k in ks])
    ax2.set_ylim(0, 106)
    ax2.set_ylabel("% of the call's cycles", color=INK2, fontsize=9)
    ax2.legend(handles=[Patch(color=c, label=l) for _, l, c in PARTS], loc="upper center",
               bbox_to_anchor=(0.5, -0.09), ncol=3, frameon=False, fontsize=8, labelcolor=INK)
    style(ax2, "Where the cycles go (operands in L2): per-channel qd8 | MXFP8 vtscale | sw | vtadd")
    fig.suptitle(f"Per-channel vs block scaling on the VME OPU, VME{CFG}MxScaleShuttleConfig "
                 f"(TE = {VLEN // 8}, {PEAK} MACs/cycle peak)",
                 color=INK, fontsize=12, x=0.01, ha="left")
    fig.tight_layout()
    out = HERE / CFG / "qd8_vs_mxfp8.png"
    fig.savefig(out, dpi=150, facecolor=SURFACE)
    print(f"wrote {out}")

    keys = [k for k in list(SERIES) + ["ds8sw_l2", "ds8ta_l2"] if k in data]
    print(f"\n{CFG}: MAC utilization % (cycles)\n{'K':>5}" + "".join(f"{k:>20}" for k in keys))
    for k in ks:
        print(f"{k:>5}" + "".join(f"{100 * data[s][k]['mac_util']:8.1f} ({data[s][k]['cycles']:>7,})"
                                  if k in data[s] else f"{'-':>20}" for s in keys))


if __name__ == "__main__":
    main()
