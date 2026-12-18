# Block-scaled FP8 on the VME OPU: opacc utilization

This compares per-channel int8 scaling (XNNPACK qd8) with block-scaled FP8 on
Saturn's outer-product unit, at M = N = 4 TE (TE = VLEN/8) and K = 32..512.
All operands are in L2, and every config's array runs at (DLEN/8)² MACs/cycle.

| kernel | scaling | where the scaling happens |
|---|---|---|
| `fp8` | none (reference) | — |
| `mxfp8` | MXFP8: e8m0 per 32 k per row/column | in every opacc, by vtscale's row/column scales |
| `mxfp8sw` | MXFP8 | in software: unscaled sf.mm per 32-k block, then each tile row scaled and added into C on the vector unit |
| `mxfp8ta` | MXFP8 | vtadd: unscaled sf.mm per block into scratch tiles, then folded into result tiles scaled |
| `ds8sw` | DeepSeek-V3 (arXiv 2412.19437 §3.3.2): FP32 per 1×128 activation tile and 128×128 weight block | in software, per 128-k block, as the paper does on the CUDA cores |
| `ds8ta` | DeepSeek-V3 | vtadd with FP32 row scales f[m] = sa[m]·sw (vtscale at e32) |
| `qd8` | per-row activation and per-channel weight scales | XNNPACK's f32 epilogue (`qd8-f32-qc8w-gemm-16x4v-minmax-vme`, NR-block pairs) |

Every vme-mxfp8-gemm output is checked bit-exact against a scalar model on
spike (`VERIFY=1`). The RTL runs' output hashes match spike's.

## V128D64 (VMEV128D64MxScaleShuttleConfig, 64 MACs/cycle), M = N = 64

MAC utilization, %:

| K | `fp8` | `mxfp8` | `mxfp8ta` | `mxfp8sw` | `ds8ta` | `ds8sw` | `qd8` |
|---|---|---|---|---|---|---|---|
| 32 | 46.1 | 46.6 | 44.4 | 32.1 | – | – | 13.5 |
| 64 | 63.2 | 61.6 | 59.7 | 29.9 | – | – | 23.0 |
| 128 | 76.1 | 73.6 | 72.0 | 28.9 | 75.6 | 65.1 | 34.5 |
| 256 | 84.7 | 81.7 | 80.3 | 28.4 | 84.8 | 63.0 | 45.1 |
| 512 | 89.8 | 86.4 | 85.2 | 28.1 | 90.3 | 61.8 | 53.7 |

![](V128D64/qd8_vs_mxfp8.png)
![](V128D64/ds_fp8.png)

- **DeepSeek-style FP8 with vtadd matches unscaled FP8.** Folding each
  128-k block in costs about 2% of cycles (one vtscale and one vtadd per tile),
  and that is hidden behind the next block's sf.mm. In software (`ds8sw`), every
  block ends in a vector-unit pass over the tiles that the OPU sits out, which
  costs about 25 points.
- **For MXFP8, vtscale is the cheapest option.** vtadd runs 1–2 points below it.
  The software version is stuck near 28%, because it reads out the whole
  accumulator every 32 k.
- **Per-channel qd8 is bound by empty cycles at these sizes.** The OPU sits
  idle during the kernel's activation packing and its f32 epilogue
  (dequantize, scale, bias, clamp), which are most of its cycles at small K.

The tile readouts keep one C row pointer per output block (see main.c). An
earlier version recomputed each tile row's address. That made the readout
loop scalar-issue bound, at 12–19 cycles a row against a vse32's 8, and
inflated every 2×2 kernel's empty cycles.


## Wider arrays, M = N = 4 TE

Here qd8 runs at MR = TE, so each call fills the tile's columns. `qd8 (MR 16)`
is the kernel at MR = 16, as XNNPACK registers it. Plots are in `<cfg>/`.

### V256D128 (VMEV256D128MxScaleShuttleConfig, 256 MACs/cycle, M = N = 128)

| K | `fp8` | `mxfp8` | `mxfp8ta` | `mxfp8sw` | `ds8ta` | `ds8sw` | `qd8` | `qd8 (MR 16)` |
|---|---|---|---|---|---|---|---|---|
| 32 | 29.4 | 31.0 | 29.8 | 20.8 | – | – | 8.2 | 7.7 |
| 64 | 46.6 | 46.4 | 45.0 | 19.1 | – | – | 13.7 | 11.8 |
| 128 | 62.0 | 61.5 | 60.2 | 18.4 | 62.7 | 53.0 | 20.6 | 16.6 |
| 256 | 75.5 | 73.6 | 72.3 | 18.0 | 75.8 | 49.7 | 28.2 | 20.8 |
| 512 | 83.7 | 81.6 | 80.6 | 17.8 | 85.0 | 48.1 | 34.3 | 24.0 |

### V256D64 (VMEV256D64MxScaleShuttleConfig, 64 MACs/cycle, M = N = 128)

| K | `fp8` | `mxfp8` | `mxfp8ta` | `mxfp8sw` | `ds8ta` | `ds8sw` | `qd8` | `qd8 (MR 16)` |
|---|---|---|---|---|---|---|---|---|
| 32 | 47.3 | 48.9 | 46.9 | 36.7 | – | – | 16.6 | 16.6 |
| 64 | 65.6 | 65.4 | 62.2 | 32.9 | – | – | 27.0 | 26.1 |
| 128 | 79.3 | 78.6 | 74.4 | 31.3 | 77.6 | 71.4 | 40.0 | 37.9 |
| 256 | 88.2 | 87.4 | 82.5 | 30.5 | 86.5 | 67.5 | 52.6 | 49.0 |
| 512 | 93.7 | 92.6 | 87.3 | 30.1 | 91.7 | 65.6 | 62.4 | 57.3 |

### V512D256 (VMEV512D256MxScaleShuttleConfig, 1024 MACs/cycle, M = N = 256)

| K | `fp8` | `mxfp8` | `mxfp8ta` | `mxfp8sw` | `ds8ta` | `ds8sw` | `qd8` | `qd8 (MR 16)` |
|---|---|---|---|---|---|---|---|---|
| 32 | 6.8 | 15.7 | 16.1 | 11.8 | – | – | 3.5 | 2.9 |
| 64 | 25.6 | 27.6 | 27.5 | 10.9 | – | – | 6.1 | 4.3 |
| 128 | 36.7 | 42.2 | 42.2 | 10.4 | 42.9 | 36.8 | 9.0 | 5.5 |
| 256 | 48.3 | 55.2 | 57.6 | 10.2 | 59.7 | 33.9 | 11.2 | 6.2 |
| 512 | 44.4 | 51.8 | 55.8 | 9.5 | 62.4 | 29.0 | 11.9 | 6.5 |

### V512D128 (VMEV512D128MxScaleShuttleConfig, 256 MACs/cycle, M = N = 256)

| K | `fp8` | `mxfp8` | `mxfp8ta` | `mxfp8sw` | `ds8ta` | `ds8sw` | `qd8` | `qd8 (MR 16)` |
|---|---|---|---|---|---|---|---|---|
| 32 | 16.9 | 31.2 | 31.1 | 24.3 | – | – | 8.0 | 7.3 |
| 64 | 46.7 | 48.4 | 46.7 | 20.6 | – | – | 14.6 | 11.7 |
| 128 | 60.7 | 64.2 | 62.1 | 19.1 | 64.1 | 59.4 | 22.3 | 16.3 |
| 256 | 72.8 | 77.3 | 74.3 | 18.4 | 77.5 | 52.3 | 29.5 | 19.7 |
| 512 | 75.2 | 79.4 | 79.1 | 17.8 | 83.7 | 47.7 | 33.8 | 21.1 |

- **At VLEN 256, the scaling results carry over.** `ds8ta` tracks unscaled
  FP8, `mxfp8` and `mxfp8ta` sit a few points below, and software scaling falls
  further behind as the array widens (18% at V256D128).
- **qd8 drops sharply on the wide arrays**, even at MR = TE, because its
  epilogue and packing don't scale with the array.
- **At VLEN 512 (M = N = 256), the unscaled `fp8` reference is unexplained.**
  It runs slower than the scaled kernels, which issue the same sf.mm plus
  more work (V512D256 at K = 32: 30k cycles against mxfp8's 13k). The extra
  cycles are all OPU-empty, which points to the memory system: at K = 512, A, B and C
  total 512 KB. Compare scaled kernels with each
  other at VLEN 512, not with this reference, until that's understood.
## Files

- `<cfg>/mxfp8.csv`: `opacc_util.py` per timed call, with its cycles split
  into opacc / vtscale / vtadd / waiting / empty, plus MAC utilization and the
  output hash.
- `<cfg>/qd8.csv`: zephyr-chipyard-sw `tests/xnn-vme-ukernel/opu_util.py`
  for the qd8 kernel at the same shapes. At V128D64 this is harness shapes
  33–37, from an earlier MxScale simulator; the int8 path is unaffected by vtadd.
- `<cfg>/mxfp8.md`: the same as a table.
- `<cfg>/qd8_mr16.csv`: qd8 at MR = 16 (configs with TE > 16).
- `<cfg>/spike.out`: spike's output for the verifying build (PASSED lines and
  the reference hashes).
- `opu-trace.sh`, `opacc_util.py`, `plot_qd8_vs_mxfp8.py`, `plot_ds.py`.

## Reproducing

From `generators/saturn/benchmarks`, with chipyard's `env.sh` sourced:

```sh
CF="-I./env -I./common -I./vme-mxfp8-gemm -I../../../tests -DPREALLOCATE=1 -mcmodel=medany -static -O2 -g \
    -ffast-math -fno-common -fno-builtin-printf -fno-tree-loop-distribute-patterns \
    -march=rv64gcv_zfh_zvfh -mabi=lp64d -std=gnu99"
L="common/syscalls.c common/crt.S -static -nostdlib -nostartfiles -lm -lgcc -T common/test.ld"
# V128D64; for VLEN 256 / 512 add -DMAX_M=256 -DMAX_N=256 -DVME_HASH_WORDS
riscv64-unknown-elf-gcc $CF -DVME_KSWEEP -DVERIFY=0 -o ksw.riscv vme-mxfp8-gemm/main.c $L
riscv64-unknown-elf-gcc $CF -DVME_KSWEEP -DVERIFY=1 -o ksw_verify.riscv vme-mxfp8-gemm/main.c $L

spike --isa=rv64gcv_zfh_zvfh_zvl128b_zvt16t_zvti8i32mm_zvtofp8fmm_xvtadd -p1 ksw_verify.riscv  # spike.out
# RTL (sims/vcs: make CONFIG=VMEV128D64MxScaleShuttleConfig first)
CONFIG=VMEV128D64MxScaleShuttleConfig vme-mxfp8-gemm/results/opu-trace.sh ksw.riscv
OPU_PEAK=64 python3 vme-mxfp8-gemm/results/opacc_util.py runs/ksw --csv vme-mxfp8-gemm/results/V128D64/mxfp8.csv
python3 vme-mxfp8-gemm/results/plot_qd8_vs_mxfp8.py V128D64
python3 vme-mxfp8-gemm/results/plot_ds.py V128D64
```

`spike` is chipyard's riscv-isa-sim with the Saturn VME models (xvtseqfma,
xvtscale, xvtadd). With `+opu_trace=1`, an RTL run takes about 30 minutes for the V128D64 sweep
and about 3 hours at VLEN 512.
