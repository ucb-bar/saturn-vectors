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
// Prints, per run: MXGEMM <name> <variant> M N K cycles hash, and the timed
// call's mcycle window (MXW ...) for the +opu_trace=1 analysis (opacc_util.py).
// VERIFY=1 (default) also checks C bit-exact against a scalar reference; it's
// slow in RTL simulation, so RTL runs use -DVERIFY=0 and compare hashes with
// spike's (spike --isa=..._xvtscale: the same per-k FMA and vtscale).
//
// -DVME_TCM_BASE=0x70000000: A, B and the scales in the core's TCM.

#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include "vme_gemm.h"

#ifndef VERIFY
#define VERIFY 1
#endif
#define MAX_M 64
#define MAX_N 64
#define MAX_K 512
#define BLK 32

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
      for (size_t r = 0; r < te; r++) {
        for (size_t t = 0; t < 4; t++) {
          uint32_t* dst = c + (m0 + (t >> 1) * te + r) * N + n0 + (t & 1) * te;
          VME_VTMV_V_T(16, vme_tss(t, VME_TSS_ROW, r));
          asm volatile("vse32.v v16, (%0)" : : "r"(dst) : "memory");
        }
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
        for (size_t r = 0; r < te; r++) {
          for (size_t t = 0; t < 4; t++) {
            uint32_t* dst = c + (m0 + (t >> 1) * te + r) * N + n0 + (t & 1) * te;
            long ea = ((long)sap[(t >> 1) * te + r] - 127) << 23;
            VME_VTMV_V_T(16, vme_tss(t, VME_TSS_ROW, r));
            if (t & 1) asm volatile("vadd.vx v20, v8, %0" : : "r"(ea));
            else       asm volatile("vadd.vx v20, v4, %0" : : "r"(ea));
            if (kb == 0)
              asm volatile("vfmul.vv v24, v16, v20\n\tvse32.v v24, (%0)" : : "r"(dst) : "memory");
            else
              asm volatile("vle32.v v24, (%0)\n\tvfmacc.vv v24, v20, v16\n\tvse32.v v24, (%0)"
                           : : "r"(dst) : "memory");
          }
        }
      }
    }
  }
  VME_VTDISCARD();
}

enum { MODE_FP8, MODE_MXFP8, MODE_MXFP8_SW, N_MODES };
static const char* mode_names[N_MODES] = {"fp8", "mxfp8", "mxfp8sw"};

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
// that block sum times its (exact, power-of-two) scales, one rounding into C
static uint32_t ref_sw(size_t i, size_t j, size_t M, size_t N, size_t K) {
  uint32_t acc = 0;
  for (size_t kb = 0; kb < K; kb += BLK) {
    uint32_t blk = 0;
    for (size_t k = kb; k < kb + BLK; k++) blk = ref_step(blk, a_d[k*M + i] * b_d[k*N + j]);
    acc = ref_step(acc, (double)u2f(blk) * pow2d(sa[(kb/BLK)*M + i] + sb[(kb/BLK)*N + j] - 254));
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
  for (size_t i = 0; i < M; i++)
    for (size_t j = 0; j < N; j++) {
      uint32_t acc = 0;
      if (mode == MODE_MXFP8_SW) acc = ref_sw(i, j, M, N, K);
      else for (size_t k = 0; k < K; k++) acc = ref_step(acc, a_d[k*M + i] * b_d[k*N + j]);
      if (acc != c_vme[i*N + j] && failed++ < 4)
        printf("FAILED at C[%lu][%lu]: got 0x%08x expected 0x%08x\n", i, j, c_vme[i*N + j], acc);
    }
  return failed;
}
#endif

static uint32_t fnv(const uint32_t* c, size_t n) {
  uint32_t h = 2166136261u;
  for (size_t i = 0; i < n; i++) for (int b = 0; b < 32; b += 8) h = (h ^ ((c[i] >> b) & 0xff)) * 16777619u;
  return h;
}

static const char* fmt_names[4] = {"e4m3.e4m3", "e4m3.e5m2", "e5m2.e4m3", "e5m2.e5m2"};

static void gemm(int mode, size_t M, size_t N, size_t K, size_t te, int fmt_a, int fmt_b) {
  if (mode == MODE_MXFP8_SW) vme_mxgemm_2x2_sw(c_vme, M, N, K, te, fmt_a, fmt_b);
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

int main(void) {
  size_t te = vme_vsettnt_e32w1((size_t)-1);
  if (2 * te > MAX_M) { printf("TE %lu too large\n", te); exit(1); }

  // finite FP8 (top exponent bit clear), scales 2^-8..2^8
  for (size_t i = 0; i < MAX_K * MAX_M; i++) at[i] = (uint8_t)lcg() & 0xbf;
  for (size_t i = 0; i < MAX_K * MAX_N; i++) bm[i] = (uint8_t)lcg() & 0xbf;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_M; i++) sa[i] = 119 + lcg() % 17;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_N; i++) sb[i] = 119 + lcg() % 17;
  for (size_t i = 0; i < (MAX_K / BLK) * MAX_N; i++) sbf[i] = (uint32_t)sb[i] << 23;

  int any_failed = 0;
  // every format pair, small
  for (int v = 0; v < 4; v++)
    for (int s = 0; s < N_MODES; s++) any_failed |= run(2 * te, 2 * te, 64, te, v, s);
  // timing shapes, e4m3 x e4m3
  static const size_t shapes[][3] = {{32, 32, 512}, {64, 64, 256}, {64, 64, 512}};
  for (size_t i = 0; i < sizeof(shapes) / sizeof(shapes[0]); i++) {
    size_t M = shapes[i][0], N = shapes[i][1], K = shapes[i][2];
    if (M % (2 * te) || N % (2 * te)) continue;
    for (int s = 0; s < N_MODES; s++) any_failed |= run(M, N, K, te, 0, s);
  }
  return any_failed;
}
