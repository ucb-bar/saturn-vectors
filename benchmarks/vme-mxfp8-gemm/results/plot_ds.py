#!/usr/bin/env python3
"""DeepSeek-V3 style fine-grained FP8 (arXiv 2412.19437, 3.3.2) on the VME OPU, from
<cfg>/mxfp8.csv (vme-mxfp8-gemm -DVME_KSWEEP, M = N = 4 TE; see README.md):

  ds8sw  unscaled sf.mm per 128-k block, each tile row out and into C on the
         vector unit times sa[m] * sw (FP32): the paper's own scheme
  ds8ta  unscaled sf.mm per 128-k block into scratch tiles, folded into the
         result tiles by vtadd times FP32 row scales f[m] = sa[m] * sw (vtscale e32)
  fp8    the same binary's unscaled FP8 kernel (reference)
and, dashed, MXFP8 (e8m0 per 32 k): software scaling, vtadd, vtscale.

  python3 plot_ds.py [cfg]  -> <cfg>/ds_fp8.png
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
MN = 4 * VLEN // 8
PEAK = (DLEN // 8) ** 2


def load():
    out = {}
    for r in csv.DictReader(open(HERE / CFG / "mxfp8.csv")):
        if (int(r["M"]), int(r["N"])) != (MN, MN):
            continue
        tag = "" if r["variant"].startswith("ds") or r["variant"] == "fp8" else "mx_"
        out.setdefault(tag + r["variant"], {})[int(r["K"])] = dict(
            cycles=int(r["cycles"]), opacc=int(r["opacc"]), scale=int(r["vtscale"]), tadd=int(r["vtadd"]),
            wait_operand=int(r["wait_operand"]), wait_other=int(r["wait_fp8"]) + int(r["wait_other"]),
            empty=int(r["empty"]), mac_util=int(r["macs"]) / (PEAK * int(r["cycles"])))
    return out


# same hue = same mechanism; solid = DeepSeek (FP32 scales per 128 k), dashed hollow = MXFP8 (e8m0 per 32 k)
SERIES = {
    "ds8ta": ("#4a3aa7", "D", "-", "DeepSeek FP32 scales / 128 k: vtadd + FP32 row scales (ds8ta)"),
    "ds8sw": ("#1baf7a", "^", "-", "DeepSeek FP32 scales / 128 k: scaling in software (ds8sw)"),
    "fp8": ("#52514e", None, ":", "unscaled FP8 (reference)"),
    "mx_mxfp8ta": ("#4a3aa7", "D", "--", "MXFP8 e8m0 / 32 k: vtadd"),
    "mx_mxfp8": ("#eb6834", "s", "--", "MXFP8 e8m0 / 32 k: vtscale in every opacc"),
    "mx_mxfp8sw": ("#1baf7a", "^", "--", "MXFP8 e8m0 / 32 k: scaling in software"),
}
PARTS = [
    ("opacc", "sf.mm firing (opacc)", "#2a78d6"),
    ("scale", "vtscale", "#1baf7a"),
    ("tadd", "vtadd", "#4a3aa7"),
    ("wait_operand", "sf.mm waiting on an operand", "#eda100"),
    ("wait_other", "sf.mm waiting, other (incl. FP8 accumulate)", "#e87ba4"),
    ("empty", "OPU empty (loads, readout, scaling, loop)", "#c9c7c1"),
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
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(11, 12), facecolor=SURFACE, gridspec_kw={"height_ratios": [1, 1.1]})
    for key, (color, mk, ls, label) in SERIES.items():
        s = data.get(key)
        if not s:
            continue
        kk = sorted(s)
        hollow = ls == "--"
        ax1.plot(kk, [100 * s[k]["mac_util"] for k in kk], color=color, marker=mk, linestyle=ls,
                 linewidth=1.5 if hollow else 2.2, markersize=6,
                 markerfacecolor=SURFACE if hollow else color, markeredgecolor=color if hollow else SURFACE,
                 markeredgewidth=1.5 if hollow else 1, label=label)
    ks = sorted({k for s in data.values() for k in s})
    ax1.set_xscale("log", base=2)
    ax1.set_xticks(ks)
    ax1.set_xticklabels([str(k) for k in ks])
    ax1.set_ylim(0, 100)
    ax1.set_ylabel(f"MAC utilization (% of {PEAK} MACs/cycle)", color=INK2, fontsize=9)
    style(ax1, f"MAC utilization, M = N = {MN} (operands in L2)")
    ax1.grid(True, axis="x", color=GRID, linewidth=0.8)
    ax1.legend(loc="upper left", frameon=False, fontsize=8, labelcolor=INK)

    bars = [("mx_mxfp8sw", "MX sw"), ("ds8sw", "DS sw"), ("mx_mxfp8ta", "MX vtadd"), ("ds8ta", "DS vtadd")]
    kb = [128, 256, 512]
    w = 0.2
    for i, (key, short) in enumerate(bars):
        s = data.get(key, {})
        xs = [j + (i - (len(bars) - 1) / 2) * (w + 0.02) for j, k in enumerate(kb) if k in s]
        kk = [k for k in kb if k in s]
        bottom = [0.0] * len(kk)
        for part, _, color in PARTS:
            vals = [100 * s[k][part] / s[k]["cycles"] for k in kk]
            ax2.bar(xs, vals, bottom=bottom, width=w, color=color, edgecolor=SURFACE, linewidth=0.8)
            bottom = [b + v for b, v in zip(bottom, vals)]
        for x in xs:
            ax2.text(x, 101.5, short, ha="center", fontsize=7, color=INK2)
    ax2.set_xticks(range(len(kb)))
    ax2.set_xticklabels([str(k) for k in kb])
    ax2.set_ylim(0, 106)
    ax2.set_ylabel("% of the call's cycles", color=INK2, fontsize=9)
    ax2.legend(handles=[Patch(color=c, label=l) for _, l, c in PARTS], loc="upper center",
               bbox_to_anchor=(0.5, -0.09), ncol=3, frameon=False, fontsize=8, labelcolor=INK)
    style(ax2, "Where the cycles go: MXFP8 (32-k blocks) vs DeepSeek (128-k blocks), software vs vtadd")
    fig.suptitle(f"DeepSeek-V3 fine-grained FP8 on the VME OPU, VME{CFG}MxScaleShuttleConfig",
                 color=INK, fontsize=12, x=0.01, ha="left")
    fig.tight_layout()
    out = HERE / CFG / "ds_fp8.png"
    fig.savefig(out, dpi=150, facecolor=SURFACE)
    print(f"wrote {out}")
    keys = [k for k in SERIES if k in data]
    print(f"\nMAC utilization % (cycles)\n{'K':>5}" + "".join(f"{k:>20}" for k in keys))
    for k in ks:
        print(f"{k:>5}" + "".join(f"{100 * data[s][k]['mac_util']:8.1f} ({data[s][k]['cycles']:>7,})"
                                  if k in data[s] else f"{'-':>20}" for s in keys))


if __name__ == "__main__":
    main()
