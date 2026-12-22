// vme-mxfp8-gemm: OCP MXFP8 block-scaled GEMM on the VME OPU (vtscale), next
// to the same GEMM unscaled and to MXFP8 with the scaling done in software,
// for opacc utilization.
//
//   C[M][N] = sum_k (A[k][m] * 2^(sa[k/32][m]-127)) * (B[k][n] * 2^(sb[k/32][n]-127))
//
// A (at[k*M + m]) and B (b[k*N + n]) are k-major FP8 (e4m3 or e5m2), sa/sb
// e8m0 scales per 32-k block and row (column). Each term is rounded into the
// FP32 accumulator on its own (the OPU's per-k FMA, frm = RNE).
//
// Kernel: vme_gemm_2x2's 2x2 grid of tiles (M, N multiples of 2*TE). Per 32-k
// block it loads the block's 2 x TE row scales and 2 x TE column scales into
// v0/v8/v16/v24 -- free between the last sf.mm of one block and the first
// operand load of the next -- and gives each tile its pair with 8 vtscale;
// then 8 k-steps of 4 rows each and 4 sf.mm. The unscaled kernel is the same
// without the scale loads and vtscale.
//
// Software scaling (variant mxfp8sw, vme_mxgemm_2x2_sw), the baseline vtscale
// replaces: per 32-k block the unscaled kernel's 8 k-steps into freshly zeroed
// tiles, then every tile row moved out, scaled by 2^(sa-127) * 2^(sb-127) and
// added into C in memory in FP32 -- as Saturn_P3109's opu-layer "sw" GEMM
// does. Its rounding differs from vtscale's (one per k within a block, one per
// block into C), so its hash differs; VERIFY checks it against that model.
//
// vtadd (variant mxfp8ta, vme_mxgemm_ta; useOpuTileAdd): per 32-k block, the
// unscaled sf.mm into scratch tiles 0 and 1 (C rows m0.., columns n0.. and
// n0+te..), then vtscale gives result tiles 2 and 3 the block's scales and
// vtadd folds 0 into 2 and 1 into 3, scaled and rounded once into FP32 -- the
// software variant's rounding, so its hash must equal mxfp8sw's. Only two tiles
// take sf.mm, so it covers te x 2te of C per pass. -DVME_NO_VTADD leaves it out
// (spike: --isa=..._xvtadd, which implies xvtscale).
//
// ds8e8ta: DeepSeek's blocks (below) with UE8M0 scales, each rounded up to a
// power of two (as DeepSeek-V3.1), by the same kernel at 128 k per block: only
// e8m0 row and column scales, so it runs on power-of-two vtadd
// (opuTileAddF32Scale off), which builds with -DVME_TADD_POW2 to skip ds8ta.
// ds8f8ta: ds8ta's kernel on FP8-precision row scales (opuTileAddFP8Scale): vtscale
// rounds each f = sa * sw to 4 significant bits (RNE) and vtadd multiplies by
// that; build with -DVME_TADD_FP8.
// -DVME_MODES=<mask> runs a subset of the modes (bit i: mode_names[i]).
//
// Prints, per run: MXGEMM <name> <variant> M N K cycles hash, and the timed
// call's mcycle window (MXW ...) for the +opu_trace=1 analysis (opacc_util.py).
// VERIFY=1 (default) also checks C bit-exact against a scalar reference; it's
// slow in RTL simulation, so RTL runs use -DVERIFY=0 and compare hashes with
// spike's (spike --isa=..._xvtadd: the same per-k FMA, vtscale and vtadd).
//
// -DVME_TCM_BASE=0x70000000: A, B and the scales in the core's TCM.
// -DVME_KSWEEP: instead of the shapes below, K = 32..512 at M = N = 4 TE, every
// mode (results/ in this directory); -DMAX_M=256 -DMAX_N=256 for TE 32 and 64.
//
// Readouts keep one C row pointer per output block, bumped by N per tile row:
// recomputing the row address (a mul for a runtime N) made the readout loop
// scalar-issue bound at ~12-19 cycles a row against a vse32's 8.

#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include "vme_gemm.h"

#ifndef VERIFY
#define VERIFY 1
#endif
#ifndef MAX_M  // -DMAX_M=256 -DMAX_N=256 for the K sweep at TE 32 / 64 (M = N = 4 TE)
#define MAX_M 64
#endif
#ifndef MAX_N
#define MAX_N 64
#endif
#define MAX_K 512
#define BLK 32
// DeepSeek-V3 style (arXiv 2412.19437, 3.3.2): FP32 scales per 1 x 128 activation
// tile (row m, 128 k) and per 128 x 128 weight block (128 k, 128 n)
#define DSBLK 128
#define DS_NWB ((MAX_N + DSBLK - 1) / DSBLK)

static inline size_t rdcycle(void) { size_t c; asm volatile("csrr %0, mcycle" : "=r"(c)); return c; }

#ifdef VME_TCM_BASE
static uint8_t* const at = (uint8_t*)(VME_TCM_BASE);
static uint8_t* const bm = (uint8_t*)(VME_TCM_BASE) + MAX_K * MAX_M;
static uint8_t* const sa = (uint8_t*)(VME_TCM_BASE) + MAX_K * (MAX_M + MAX_N);
static uint8_t* const sb = (uint8_t*)(VME_TCM_BASE) + MAX_K * (MAX_M + MAX_N) + (MAX_K / BLK) * MAX_M;
#else
static uint8_t at[MAX_K * MAX_M] __attribute__((aligned(64)));
static uint8_t bm[MAX_K * MAX_N] __attribute__((aligned(64)));
static uint8_t sa[(MAX_K / BLK) * MAX_M] __attribute__((aligned(64)));
static uint8_t sb[(MAX_K / BLK) * MAX_N] __attribute__((aligned(64)));
#endif
static uint32_t c_vme[MAX_M * MAX_N] __attribute__((aligned(64)));
// The column scales as FP32 2^(sb-127), for the software-scaled kernel: an e8m0
// code is an FP32 exponent field, so this is sb << 23. Made outside the timed
// call, as a layer's weight scales would be prepared offline.
#ifdef VME_TCM_BASE
static uint32_t* const sbf = (uint32_t*)((VME_TCM_BASE) + MAX_K * (MAX_M + MAX_N) + (MAX_K / BLK) * (MAX_M + MAX_N));
#else
static uint32_t sbf[(MAX_K / BLK) * MAX_N] __attribute__((aligned(64)));
#endif

static float dsa[(MAX_K / DSBLK) * MAX_M] __attribute__((aligned(64)));  // [k/128][m]
static float dsw[(MAX_K / DSBLK) * DS_NWB] __attribute__((aligned(64)));  // [k/128][n/128]
// ds8e8ta: the same blocks with UE8M0 scales (as DeepSeek-V3.1): each FP32 scale
// rounded up to a power of two, as e8m0; the weight block's per column, for vtscale
static uint8_t dsa8[(MAX_K / DSBLK) * MAX_M] __attribute__((aligned(64)));  // [k/128][m]
static uint8_t dsw8c[(MAX_K / DSBLK) * MAX_N] __attribute__((aligned(64))); // [k/128][n]

static uint32_t lcg_state = 1;
static uint32_t lcg(void) { lcg_state = lcg_state * 1664525u + 1013904223u; return lcg_state >> 8; }

// Per 32-k block: row scales of the two m-blocks, column scales of the two n-blocks
static inline void vme_mx_scales(const uint8_t* sa_p, const uint8_t* sb_p, size_t te) {
  VME_LOAD_ROW("v0", sa_p); VME_LOAD_ROW("v8", sa_p + te);
  VME_LOAD_ROW("v16", sb_p); VME_LOAD_ROW("v24", sb_p + te);
  VME_VTSCALE(vme_tss(0, VME_TSS_ROW, 0), 0);  VME_VTSCALE(vme_tss(1, VME_TSS_ROW, 0), 0);
  VME_VTSCALE(vme_tss(2, VME_TSS_ROW, 0), 8);  VME_VTSCALE(vme_tss(3, VME_TSS_ROW, 0), 8);
  VME_VTSCALE(vme_tss(0, VME_TSS_COL, 0), 16); VME_VTSCALE(vme_tss(2, VME_TSS_COL, 0), 16);
  VME_VTSCALE(vme_tss(1, VME_TSS_COL, 0), 24); VME_VTSCALE(vme_tss(3, VME_TSS_COL, 0), 24);
}

// C = A^T B (scaled: MXFP8 with sa/sb); M, N multiples of 2*te, K of 32
static void vme_mxgemm_2x2(uint32_t* c, size_t M, size_t N, size_t K, size_t te,
                           int fmt_a, int fmt_b, int scaled) {
  for (size_t m0 = 0; m0 < M; m0 += 2*te) {
    for (size_t n0 = 0; n0 < N; n0 += 2*te) {
      if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
      vme_vsettm(te);
      vme_vsettk(4);
      VME_VTZERO(0); VME_VTZERO(1); VME_VTZERO(2); VME_VTZERO(3);
      for (size_t kb = 0; kb < K; kb += BLK) {
        if (scaled) vme_mx_scales(sa + (kb / BLK) * M + m0, sb + (kb / BLK) * N + n0, te);
        for (size_t k0 = kb; k0 < kb + BLK; k0 += 4) {
          const uint8_t* a0 = at + k0*M + m0;
          const uint8_t* bb = bm + k0*N + n0;
          vme_load_k4(a0, a0 + te, bb, bb + te, M, N, 4);
          if (fmt_a) {
            VME_MM_E5_E4(0, 0, 16); VME_MM_E5_E4(1, 0, 24);
            VME_MM_E5_E4(2, 8, 16); VME_MM_E5_E4(3, 8, 24);
          } else {
            VME_MM_E4_E4(0, 0, 16); VME_MM_E4_E4(1, 0, 24);
            VME_MM_E4_E4(2, 8, 16); VME_MM_E4_E4(3, 8, 24);
          }
        }
      }
      vme_vsettnt_e32w1(te);
      // C row pointers bumped per row and the 4 tiles unrolled: recomputing each
      // tile row's address (with a mul when N isn't a constant) made this loop
      // scalar-issue bound, ~12-19 cycles a row against a vse32's 8
      uint32_t* d0 = c + m0 * N + n0;  // tiles 0, 1: C rows m0..
      uint32_t* d2 = d0 + te * N;      // tiles 2, 3: C rows m0+te..
      for (size_t r = 0; r < te; r++, d0 += N, d2 += N) {
        VME_VTMV_V_T(16, vme_tss(0, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d0) : "memory");
        VME_VTMV_V_T(16, vme_tss(1, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d0 + te) : "memory");
        VME_VTMV_V_T(16, vme_tss(2, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d2) : "memory");
        VME_VTMV_V_T(16, vme_tss(3, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d2 + te) : "memory");
      }
    }
  }
  VME_VTDISCARD();
}

// MXFP8 with the scaling in software (see the top): per 32-k block, unscaled
// FP8 sf.mm into zeroed tiles, then each tile row (e32, LMUL 4) out to v16,
// times its scales v20 = column factors (v4 / v8, from sbf) with the row's
// (sa - 127) added to their exponents -- exact, the codes keep it normal -- and
// into C: stored on the first block, vfmacc'd into the loaded row after that.
// The OPU idles while a block's rows are scaled.
static void vme_mxgemm_2x2_sw(uint32_t* c, size_t M, size_t N, size_t K, size_t te,
                              int fmt_a, int fmt_b) {
  for (size_t m0 = 0; m0 < M; m0 += 2*te) {
    for (size_t n0 = 0; n0 < N; n0 += 2*te) {
      for (size_t kb = 0; kb < K; kb += BLK) {
        if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
        vme_vsettm(te);
        vme_vsettk(4);
        VME_VTZERO(0); VME_VTZERO(1); VME_VTZERO(2); VME_VTZERO(3);
        for (size_t k0 = kb; k0 < kb + BLK; k0 += 4) {
          const uint8_t* a0 = at + k0*M + m0;
          const uint8_t* bb = bm + k0*N + n0;
          vme_load_k4(a0, a0 + te, bb, bb + te, M, N, 4);
          if (fmt_a) {
            VME_MM_E5_E4(0, 0, 16); VME_MM_E5_E4(1, 0, 24);
            VME_MM_E5_E4(2, 8, 16); VME_MM_E5_E4(3, 8, 24);
          } else {
            VME_MM_E4_E4(0, 0, 16); VME_MM_E4_E4(1, 0, 24);
            VME_MM_E4_E4(2, 8, 16); VME_MM_E4_E4(3, 8, 24);
          }
        }
        vme_vsettnt_e32w1(te);
        const uint32_t* sbp = sbf + (kb / BLK) * N + n0;
        const uint8_t* sap = sa + (kb / BLK) * M + m0;
        asm volatile("vle32.v v4, (%0)" : : "r"(sbp) : "memory");
        asm volatile("vle32.v v8, (%0)" : : "r"(sbp + te) : "memory");
        // (C row pointers bumped per row, tiles unrolled: see vme_mxgemm_2x2)
        uint32_t* d0 = c + m0 * N + n0;
        uint32_t* d2 = d0 + te * N;
        for (size_t r = 0; r < te; r++, d0 += N, d2 += N) {
          const long ea0 = ((long)sap[r] - 127) << 23, ea1 = ((long)sap[te + r] - 127) << 23;
#define MXSW_ROW(t, VB, ea, dst)                                                                  \
          VME_VTMV_V_T(16, vme_tss(t, VME_TSS_ROW, r));                                           \
          asm volatile("vadd.vx v20, " VB ", %0" : : "r"(ea));                                    \
          if (kb == 0)                                                                            \
            asm volatile("vfmul.vv v24, v16, v20\n\tvse32.v v24, (%0)" : : "r"(dst) : "memory");   \
          else                                                                                    \
            asm volatile("vle32.v v24, (%0)\n\tvfmacc.vv v24, v20, v16\n\tvse32.v v24, (%0)"        \
                         : : "r"(dst) : "memory");
          MXSW_ROW(0, "v4", ea0, d0) MXSW_ROW(1, "v8", ea0, d0 + te)
          MXSW_ROW(2, "v4", ea1, d2) MXSW_ROW(3, "v8", ea1, d2 + te)
#undef MXSW_ROW
        }
      }
    }
  }
  VME_VTDISCARD();
}

// DeepSeek-V3 fine-grained FP8 with the scaling in software, as the paper does on
// the CUDA cores (variant ds8sw): per 128-k block, unscaled sf.mm into freshly
// zeroed tiles -- the OPU's per-k FP32 accumulation, so no extra promotion
// interval is needed -- then each tile row out to v16 and into C in FP32, times
// s = sa[m] * sw (FP32, the row's activation scale times the 128 x 128 weight
// block's, one scalar since 2 te <= 128): vfmul.vf on the first block, vfmacc.vf
// into the loaded C row after that. The OPU idles while a block's rows are scaled.
static void vme_dsgemm_2x2_sw(uint32_t* c, size_t M, size_t N, size_t K, size_t te,
                              int fmt_a, int fmt_b) {
  for (size_t m0 = 0; m0 < M; m0 += 2*te) {
    for (size_t n0 = 0; n0 < N; n0 += 2*te) {
      for (size_t kb = 0; kb < K; kb += DSBLK) {
        if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
        vme_vsettm(te);
        vme_vsettk(4);
        VME_VTZERO(0); VME_VTZERO(1); VME_VTZERO(2); VME_VTZERO(3);
        for (size_t k0 = kb; k0 < kb + DSBLK; k0 += 4) {
          const uint8_t* a0 = at + k0*M + m0;
          const uint8_t* bb = bm + k0*N + n0;
          vme_load_k4(a0, a0 + te, bb, bb + te, M, N, 4);
          if (fmt_a) {
            VME_MM_E5_E4(0, 0, 16); VME_MM_E5_E4(1, 0, 24);
            VME_MM_E5_E4(2, 8, 16); VME_MM_E5_E4(3, 8, 24);
          } else {
            VME_MM_E4_E4(0, 0, 16); VME_MM_E4_E4(1, 0, 24);
            VME_MM_E4_E4(2, 8, 16); VME_MM_E4_E4(3, 8, 24);
          }
        }
        vme_vsettnt_e32w1(te);
        const float w = dsw[(kb / DSBLK) * DS_NWB + n0 / DSBLK];
        const float* sap = dsa + (kb / DSBLK) * M + m0;
        // (C row pointers bumped per row, tiles unrolled: see vme_mxgemm_2x2)
        uint32_t* d0 = c + m0 * N + n0;
        uint32_t* d2 = d0 + te * N;
        for (size_t r = 0; r < te; r++, d0 += N, d2 += N) {
          const float s0 = sap[r] * w, s1 = sap[te + r] * w;
#define DSSW_ROW(t, s, dst)                                                                       \
          VME_VTMV_V_T(16, vme_tss(t, VME_TSS_ROW, r));                                           \
          if (kb == 0)                                                                            \
            asm volatile("vfmul.vf v24, v16, %1\n\tvse32.v v24, (%0)" : : "r"(dst), "f"(s) : "memory"); \
          else                                                                                    \
            asm volatile("vle32.v v24, (%0)\n\tvfmacc.vf v24, %1, v16\n\tvse32.v v24, (%0)"        \
                         : : "r"(dst), "f"(s) : "memory");
          DSSW_ROW(0, s0, d0) DSSW_ROW(1, s0, d0 + te)
          DSSW_ROW(2, s1, d2) DSSW_ROW(3, s1, d2 + te)
#undef DSSW_ROW
        }
      }
    }
  }
  VME_VTDISCARD();
}

#ifndef VME_NO_VTADD
// MXFP8 with vtadd (see the top): scratch tiles 0, 1 accumulate a block unscaled,
// A rows in v0, v2, v4, v6, the two B column blocks' in v16.. and v24..; the
// block's row scales go to v8 and its column scales to v10 / v12 (free during
// the k-steps), then into result tiles 2, 3 by vtscale, and vtadd folds 0 -> 2
// and 1 -> 3. M a multiple of te, N of 2*te. blk k per block, its e8m0 row
// scales at sar[(kb/blk)*M + m] and column scales at sbr[(kb/blk)*N + n]: MXFP8's
// 32-k blocks (mxfp8ta), or DeepSeek's 128 with UE8M0 scales (ds8e8ta), which
// needs only power-of-two vtadd (opuTileAddF32Scale off).
static void vme_mxgemm_ta(uint32_t* c, size_t M, size_t N, size_t K, size_t te,
                          int fmt_a, int fmt_b, size_t blk, const uint8_t* sar, const uint8_t* sbr) {
  for (size_t m0 = 0; m0 < M; m0 += te) {
    for (size_t n0 = 0; n0 < N; n0 += 2*te) {
      if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
      vme_vsettm(te);
      vme_vsettk(4);
      VME_VTZERO(2); VME_VTZERO(3);
      for (size_t kb = 0; kb < K; kb += blk) {
        VME_VTZERO(0); VME_VTZERO(1);  // (also resets their scales: unscaled sf.mm)
        for (size_t k0 = kb; k0 < kb + blk; k0 += 4) {
          const uint8_t* a0 = at + k0*M + m0;
          const uint8_t* b0 = bm + k0*N + n0;
          const uint8_t* b1 = b0 + te;
          VME_LOAD_ROW("v0", a0);       VME_LOAD_ROW("v16", b0);       VME_LOAD_ROW("v24", b1);
          VME_LOAD_ROW("v2", a0 + M);   VME_LOAD_ROW("v18", b0 + N);   VME_LOAD_ROW("v26", b1 + N);
          VME_LOAD_ROW("v4", a0 + 2*M); VME_LOAD_ROW("v20", b0 + 2*N); VME_LOAD_ROW("v28", b1 + 2*N);
          VME_LOAD_ROW("v6", a0 + 3*M); VME_LOAD_ROW("v22", b0 + 3*N); VME_LOAD_ROW("v30", b1 + 3*N);
          if (fmt_a) { VME_MM_E5_E4(0, 0, 16); VME_MM_E5_E4(1, 0, 24); }
          else       { VME_MM_E4_E4(0, 0, 16); VME_MM_E4_E4(1, 0, 24); }
        }
        const uint8_t* sa_p = sar + (kb / blk) * M + m0;
        const uint8_t* sb_p = sbr + (kb / blk) * N + n0;
        VME_LOAD_ROW("v8", sa_p); VME_LOAD_ROW("v10", sb_p); VME_LOAD_ROW("v12", sb_p + te);
        VME_VTSCALE(vme_tss(2, VME_TSS_ROW, 0), 8);  VME_VTSCALE(vme_tss(3, VME_TSS_ROW, 0), 8);
        VME_VTSCALE(vme_tss(2, VME_TSS_COL, 0), 10); VME_VTSCALE(vme_tss(3, VME_TSS_COL, 0), 12);
        VME_VTADD(2, 0); VME_VTADD(3, 1);
      }
      vme_vsettnt_e32w1(te);
      // (C row pointer bumped per row, tiles unrolled: see vme_mxgemm_2x2)
      uint32_t* d = c + m0 * N + n0;
      for (size_t r = 0; r < te; r++, d += N) {
        VME_VTMV_V_T(16, vme_tss(2, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d) : "memory");
        VME_VTMV_V_T(16, vme_tss(3, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d + te) : "memory");
      }
    }
  }
  VME_VTDISCARD();
}

// DeepSeek-V3 fine-grained FP8 with vtadd and FP32 row scales (variant ds8ta;
// useOpuTileAdd, vtscale under e32w1): per 128-k block, unscaled sf.mm into
// scratch tiles 0, 1; then, at the tile-move vtype, the block's row factors
// f[m] = sa[m] * sw (vle32 + vfmul.vf, v8..v11) go to result tiles 2 and 3 by
// vtscale, and vtadd folds 0 -> 2 and 1 -> 3 times f, rounded once into FP32 --
// ds8sw's rounding, so its hash must equal ds8sw's. M a multiple of te, N of 2*te
// (2 te <= 128, so one weight block per pass).
static void vme_dsgemm_ta(uint32_t* c, size_t M, size_t N, size_t K, size_t te,
                          int fmt_a, int fmt_b) {
  for (size_t m0 = 0; m0 < M; m0 += te) {
    for (size_t n0 = 0; n0 < N; n0 += 2*te) {
      if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
      vme_vsettm(te);
      vme_vsettk(4);
      VME_VTZERO(2); VME_VTZERO(3);
      for (size_t kb = 0; kb < K; kb += DSBLK) {
        if (kb) {
          if (fmt_b) vme_vsettnt_e8w4_alt(te); else vme_vsettnt_e8w4(te);
          vme_vsettm(te);
          vme_vsettk(4);
        }
        VME_VTZERO(0); VME_VTZERO(1);
        for (size_t k0 = kb; k0 < kb + DSBLK; k0 += 4) {
          const uint8_t* a0 = at + k0*M + m0;
          const uint8_t* b0 = bm + k0*N + n0;
          const uint8_t* b1 = b0 + te;
          VME_LOAD_ROW("v0", a0);       VME_LOAD_ROW("v16", b0);       VME_LOAD_ROW("v24", b1);
          VME_LOAD_ROW("v2", a0 + M);   VME_LOAD_ROW("v18", b0 + N);   VME_LOAD_ROW("v26", b1 + N);
          VME_LOAD_ROW("v4", a0 + 2*M); VME_LOAD_ROW("v20", b0 + 2*N); VME_LOAD_ROW("v28", b1 + 2*N);
          VME_LOAD_ROW("v6", a0 + 3*M); VME_LOAD_ROW("v22", b0 + 3*N); VME_LOAD_ROW("v30", b1 + 3*N);
          if (fmt_a) { VME_MM_E5_E4(0, 0, 16); VME_MM_E5_E4(1, 0, 24); }
          else       { VME_MM_E4_E4(0, 0, 16); VME_MM_E4_E4(1, 0, 24); }
        }
        const float w = dsw[(kb / DSBLK) * DS_NWB + n0 / DSBLK];
        const float* sap = dsa + (kb / DSBLK) * M + m0;
        vme_vsettnt_e32w1(te);
        vme_vsettm(te);  // (a new mtype clears tm; vtscale and vtadd cover tm rows)
        asm volatile("vle32.v v8, (%0)\n\tvfmul.vf v8, v8, %1" : : "r"(sap), "f"(w) : "memory");
        VME_VTSCALE(vme_tss(2, VME_TSS_ROW, 0), 8); VME_VTSCALE(vme_tss(3, VME_TSS_ROW, 0), 8);
        VME_VTADD(2, 0); VME_VTADD(3, 1);
      }
      vme_vsettnt_e32w1(te);
      // (C row pointer bumped per row, tiles unrolled: see vme_mxgemm_2x2)
      uint32_t* d = c + m0 * N + n0;
      for (size_t r = 0; r < te; r++, d += N) {
        VME_VTMV_V_T(16, vme_tss(2, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d) : "memory");
        VME_VTMV_V_T(16, vme_tss(3, VME_TSS_ROW, r)); asm volatile("vse32.v v16, (%0)" : : "r"(d + te) : "memory");
      }
    }
  }
  VME_VTDISCARD();
}
#endif

enum { MODE_FP8, MODE_MXFP8, MODE_MXFP8_SW, MODE_DS_SW, MODE_MXFP8_TA, MODE_DS_TA, MODE_DS_E8_TA, MODE_DS_F8_TA, N_ALL_MODES };
static const char* mode_names[N_ALL_MODES] = {"fp8", "mxfp8", "mxfp8sw", "ds8sw", "mxfp8ta", "ds8ta", "ds8e8ta", "ds8f8ta"};
#ifdef VME_NO_VTADD
#define N_MODES MODE_MXFP8_TA
#else
#define N_MODES N_ALL_MODES
#endif
// -DVME_MODES=<bit mask of modes> runs only those (an RTL run's time); ds8ta's
// vtscale under e32 is illegal without FP32 row scales: -DVME_TADD_POW2 drops it.
// ds8f8ta is ds8ta's kernel on FP8-precision row scales (opuTileAddFP8Scale,
// -DVME_TADD_FP8), where vtscale rounds f to 4 significant bits: only there, and
// ds8ta's FP32-exact reference not there.
#ifndef VME_MODES
#define VME_MODES ((1u << N_ALL_MODES) - 1)
#endif
#if defined(VME_TADD_POW2)
#define VME_RUN_MODES (VME_MODES & ~(1u << MODE_DS_TA) & ~(1u << MODE_DS_F8_TA))
#elif defined(VME_TADD_FP8)
#define VME_RUN_MODES (VME_MODES & ~(1u << MODE_DS_TA))
#else
#define VME_RUN_MODES (VME_MODES & ~(1u << MODE_DS_F8_TA))
#endif
static inline int mode_on(int s) { return (VME_RUN_MODES >> s) & 1; }
static inline int mode_ds(int s) { return s == MODE_DS_SW || s == MODE_DS_TA || s == MODE_DS_E8_TA || s == MODE_DS_F8_TA; }

#if VERIFY
// --- scalar reference: exact scaled product, one RNE rounding into FP32 per k ---
static inline double pow2d(int e) { union { uint64_t u; double d; } v; v.u = (uint64_t)(e + 1023) << 52; return v.d; }
static double fp8_to_double(uint8_t x, int e5m2) {
  int sign = x >> 7, mbits = e5m2 ? 2 : 3, bias = e5m2 ? 15 : 7;
  int e = (x >> mbits) & (e5m2 ? 31 : 15), m = x & ((1 << mbits) - 1);
  double v = e == 0 ? (double)m * pow2d(1 - bias - mbits) : (double)(m | (1 << mbits)) * pow2d(e - bias - mbits);
  return sign ? -v : v;
}
static inline uint64_t d2u(double d) { uint64_t u; memcpy(&u, &d, 8); return u; }
static inline double u2d(uint64_t u) { double d; memcpy(&d, &u, 8); return d; }
static inline float u2f(uint32_t u) { float f; memcpy(&f, &u, 4); return f; }
static inline uint32_t f2u(float f) { uint32_t u; memcpy(&u, &f, 4); return u; }
// acc + p rounded to FP32 once: TwoSum gives the double sum and its exact error;
// rounding the sum to odd on an inexact error makes the conversion to FP32
// (24 <= 53 - 2 bits) round as if from the exact sum. volatile keeps
// -ffast-math from simplifying TwoSum away.
static uint32_t ref_step(uint32_t acc, double p) {
  volatile double a = (double)u2f(acc), b = p;
  volatile double s = a + b;
  volatile double bb = s - a;
  volatile double ab = s - bb;
  volatile double err = (a - ab) + (b - bb);
  double r = s;
  if (err != 0.0 && !(d2u(r) & 1)) r = u2d(d2u(r) + (((err > 0) == (r > 0)) ? 1 : (uint64_t)-1));
  return f2u((float)r);
}
static double a_d[MAX_K * MAX_M], b_d[MAX_K * MAX_N];
// mxfp8sw: per block, the unscaled products one rounding per k from +0, then
// that block sum times its (exact, power-of-two) scales, one rounding into C;
// bk k per block, e8m0 scales sar / sbr (ds8e8ta: 128, dsa8 / dsw8c)
static uint32_t ref_sw(size_t i, size_t j, size_t M, size_t N, size_t K,
                       size_t bk, const uint8_t* sar, const uint8_t* sbr) {
  uint32_t acc = 0;
  for (size_t kb = 0; kb < K; kb += bk) {
    uint32_t blk = 0;
    for (size_t k = kb; k < kb + bk; k++) blk = ref_step(blk, a_d[k*M + i] * b_d[k*N + j]);
    acc = ref_step(acc, (double)u2f(blk) * pow2d(sar[(kb/bk)*M + i] + sbr[(kb/bk)*N + j] - 254));
  }
  return acc;
}
// ds8sw: per 128-k block, the unscaled products one rounding per k from +0, then
// that block sum times s = sa * sw (rounded to FP32, as the kernel's fmul.s),
// one rounding into C (vfmul / vfmacc: the exact product, rounded once).
// f8: ds8f8ta, s then rounded to 4 significant bits (RNE), as vtscale stores it.
static float round_sig4(float x) {
  uint32_t u = f2u(x);
  if ((u & 0x7f800000) == 0x7f800000) return x;  // Inf, NaN
  uint32_t inc = ((u >> 19) & 1) && ((u & 0x7ffff) || ((u >> 20) & 1));
  return u2f(((u & 0xfff00000) + (inc << 20)));
}
static uint32_t ref_ds(size_t i, size_t j, size_t M, size_t N, size_t K, int f8) {
  uint32_t acc = 0;
  for (size_t kb = 0; kb < K; kb += DSBLK) {
    uint32_t blk = 0;
    for (size_t k = kb; k < kb + DSBLK; k++) blk = ref_step(blk, a_d[k*M + i] * b_d[k*N + j]);
    volatile float s = dsa[(kb/DSBLK)*M + i] * dsw[(kb/DSBLK)*DS_NWB + j/DSBLK];
    float f = f8 ? round_sig4(s) : s;
    acc = ref_step(acc, (double)u2f(blk) * (double)f);
  }
  return acc;
}
static int verify(size_t M, size_t N, size_t K, int fmt_a, int fmt_b, int mode) {
  int scaled = mode == MODE_MXFP8;
  for (size_t k = 0; k < K; k++) {
    for (size_t i = 0; i < M; i++) a_d[k*M + i] = fp8_to_double(at[k*M + i], fmt_a) * pow2d(scaled ? sa[(k/BLK)*M + i] - 127 : 0);
    for (size_t j = 0; j < N; j++) b_d[k*N + j] = fp8_to_double(bm[k*N + j], fmt_b) * pow2d(scaled ? sb[(k/BLK)*N + j] - 127 : 0);
  }
  int failed = 0;
  // -DVME_VERIFY_STRIDE=s checks every s-th entry of C only (RTL simulation)
#ifndef VME_VERIFY_STRIDE
#define VME_VERIFY_STRIDE 1
#endif
  for (size_t i = 0; i < M; i++)
    for (size_t j = 0; j < N; j++) {
      if ((i * N + j) % VME_VERIFY_STRIDE) continue;
      uint32_t acc = 0;
      // vtadd rounds as the software variant does
      if (mode == MODE_MXFP8_SW || mode == MODE_MXFP8_TA) acc = ref_sw(i, j, M, N, K, BLK, sa, sb);
      else if (mode == MODE_DS_E8_TA) acc = ref_sw(i, j, M, N, K, DSBLK, dsa8, dsw8c);
      else if (mode == MODE_DS_SW || mode == MODE_DS_TA || mode == MODE_DS_F8_TA)
        acc = ref_ds(i, j, M, N, K, mode == MODE_DS_F8_TA);
      else for (size_t k = 0; k < K; k++) acc = ref_step(acc, a_d[k*M + i] * b_d[k*N + j]);
      if (acc != c_vme[i*N + j] && failed++ < 4)
        printf("FAILED at C[%lu][%lu]: got 0x%08x expected 0x%08x\n", i, j, c_vme[i*N + j], acc);
    }
  return failed;
}
#endif

// FNV-1a over C's bytes; -DVME_HASH_WORDS: over 32-bit words instead, a quarter
// of the scalar work, which dominates RTL simulation time at M = N = 256
static uint32_t fnv(const uint32_t* c, size_t n) {
  uint32_t h = 2166136261u;
#ifdef VME_HASH_WORDS
  for (size_t i = 0; i < n; i++) h = (h ^ c[i]) * 16777619u;
#else
  for (size_t i = 0; i < n; i++) for (int b = 0; b < 32; b += 8) h = (h ^ ((c[i] >> b) & 0xff)) * 16777619u;
#endif
  return h;
}

static const char* fmt_names[4] = {"e4m3.e4m3", "e4m3.e5m2", "e5m2.e4m3", "e5m2.e5m2"};

static void gemm(int mode, size_t M, size_t N, size_t K, size_t te, int fmt_a, int fmt_b) {
  if (mode == MODE_MXFP8_SW) vme_mxgemm_2x2_sw(c_vme, M, N, K, te, fmt_a, fmt_b);
  else if (mode == MODE_DS_SW) vme_dsgemm_2x2_sw(c_vme, M, N, K, te, fmt_a, fmt_b);
#ifndef VME_NO_VTADD
  else if (mode == MODE_MXFP8_TA) vme_mxgemm_ta(c_vme, M, N, K, te, fmt_a, fmt_b, BLK, sa, sb);
  else if (mode == MODE_DS_E8_TA) vme_mxgemm_ta(c_vme, M, N, K, te, fmt_a, fmt_b, DSBLK, dsa8, dsw8c);
  else if (mode == MODE_DS_TA || mode == MODE_DS_F8_TA) vme_dsgemm_ta(c_vme, M, N, K, te, fmt_a, fmt_b);
#endif
  else vme_mxgemm_2x2(c_vme, M, N, K, te, fmt_a, fmt_b, mode == MODE_MXFP8);
}

static int run(size_t M, size_t N, size_t K, size_t te, int v, int mode) {
  int fmt_a = v >> 1, fmt_b = v & 1;
  const char* variant = mode_names[mode];
  gemm(mode, M, N, K, te, fmt_a, fmt_b);  // warm up
  size_t t0 = rdcycle();
  gemm(mode, M, N, K, te, fmt_a, fmt_b);
  size_t t1 = rdcycle();
  size_t cycles = t1 - t0, macs = M * N * K;
  printf("MXW %s,%s,%lu,%lu,%lu,%lu,%lu\n", fmt_names[v], variant, M, N, K, t0, t1);
  printf("MXGEMM %s %s %lu %lu %lu cycles=%lu MACs/cycle=%lu.%02lu hash=%08x\n", fmt_names[v], variant, M, N, K,
         cycles, macs / cycles, (100 * macs / cycles) % 100, fnv(c_vme, M * N));
#if VERIFY
  int failed = verify(M, N, K, fmt_a, fmt_b, mode);
  printf(failed ? "FAILED\n" : "PASSED\n");
  return failed != 0;
#else
  return 0;
#endif
}

static float u2f_scale(uint32_t e, uint32_t m) {
  uint32_t u = ((uint32_t)(123 + e % 9) << 23) | (m & 0x7fffff);
  float f; memcpy(&f, &u, 4); return f;
}

// The e8m0 scale of the least power of two >= a positive normal x
static uint8_t ue8m0_ceil(float x) {
  uint32_t u; memcpy(&u, &x, 4);
  return (uint8_t)((u >> 23) + ((u & 0x7fffff) != 0));
}

int main(void) {
  size_t te = vme_vsettnt_e32w1((size_t)-1);
  if (2 * te > MAX_M) { printf("TE %lu too large\n", te); exit(1); }

  // finite FP8 (top exponent bit clear), scales 2^-8..2^8
  for (size_t i = 0; i < MAX_K * MAX_M; i++) at[i] = (uint8_t)lcg() & 0xbf;
  for (size_t i = 0; i < MAX_K * MAX_N; i++) bm[i] = (uint8_t)lcg() & 0xbf;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_M; i++) sa[i] = 119 + lcg() % 17;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_N; i++) sb[i] = 119 + lcg() % 17;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_N; i++) sbf[i] = (uint32_t)sb[i] << 23;
  // FP32 scales 2^-4..2^4 with random significands (the paper's max-abs scales are general FP32)
  for (size_t i = 0; i < (MAX_K / DSBLK) * MAX_M; i++) dsa[i] = u2f_scale(lcg(), lcg());
  for (size_t i = 0; i < (MAX_K / DSBLK) * DS_NWB; i++) dsw[i] = u2f_scale(lcg(), lcg());
  for (size_t i = 0; i < (MAX_K / DSBLK) * MAX_M; i++) dsa8[i] = ue8m0_ceil(dsa[i]);
  for (size_t kb = 0; kb < MAX_K / DSBLK; kb++)
    for (size_t n = 0; n < MAX_N; n++) dsw8c[kb * MAX_N + n] = ue8m0_ceil(dsw[kb * DS_NWB + n / DSBLK]);

  int any_failed = 0;
#ifdef VME_SMOKE
  // -DVME_SMOKE (with VERIFY=1, for a bit-exact check in RTL simulation, where
  // the reference is slow): one 256-k run per mode in VME_MODES, te x 2te for
  // the vtadd kernels, 2te x 2te (their least) for the others
  for (int s = 0; s < N_MODES; s++) {
    int ta = s == MODE_MXFP8_TA || s == MODE_DS_TA || s == MODE_DS_E8_TA || s == MODE_DS_F8_TA;
    if (mode_on(s)) any_failed |= run(ta ? te : 2 * te, 2 * te, 256, te, 0, s);
  }
  return any_failed;
#endif
#ifdef VME_KSWEEP
  // K sweep at M = N = 4 TE, e4m3 x e4m3, every mode (the DeepSeek ones at K a
  // multiple of 128): the opacc-utilization sweeps (needs MAX_M, MAX_N >= 4 TE)
  if (4 * te > MAX_M || 4 * te > MAX_N) { printf("TE %lu too large for the K sweep\n", te); exit(1); }
  static const size_t ks[] = {32, 64, 128, 256, 512};
  for (size_t i = 0; i < sizeof(ks) / sizeof(ks[0]); i++)
    for (int s = 0; s < N_MODES; s++) {
      if (!mode_on(s) || (mode_ds(s) && ks[i] % DSBLK)) continue;
      any_failed |= run(4 * te, 4 * te, ks[i], te, 0, s);
    }
  return any_failed;
#endif
  // every format pair, small (K = 128: one ds8 block)
  for (int v = 0; v < 4; v++)
    for (int s = 0; s < N_MODES; s++) if (mode_on(s)) any_failed |= run(2 * te, 2 * te, 128, te, v, s);
  // timing shapes, e4m3 x e4m3
  static const size_t shapes[][3] = {{32, 32, 512}, {64, 64, 256}, {64, 64, 512}};
  for (size_t i = 0; i < sizeof(shapes) / sizeof(shapes[0]); i++) {
    size_t M = shapes[i][0], N = shapes[i][1], K = shapes[i][2];
    if (M % (2 * te) || N % (2 * te)) continue;
    for (int s = 0; s < N_MODES; s++) if (mode_on(s) && !(mode_ds(s) && K % DSBLK)) any_failed |= run(M, N, K, te, 0, s);
  }
  return any_failed;
}
