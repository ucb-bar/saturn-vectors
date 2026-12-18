// Directed tests for vtscale (OCP MXFP8 block scaling, e8m0 scales) on the
// Saturn VME FP8 path. Numerics are the RTL's: per element, tk sequential
// FP32 FMAs, acc += (a * 2^(sa-127)) * (b * 2^(sb-127)), one rounding per k
// (RNE here). On spike run with _xvtscale (implies _xvtseqfma).
//
// The reference computes each step in double, where the scaled product and
// the sum are exact for the operand/scale ranges used by the random tests
// (all bits fall within a 53-bit window), then rounds once to float. Bit
// patterns are compared as integers (the benchmarks build with -ffast-math).

#include <stdio.h>
#include <stdint.h>
#include <string.h>
#include "vme.h"

#define MAX_TE 64

static int failures = 0;
#define CHECK(cond, ...) do { if (!(cond)) { failures++; printf("FAIL %s:%d: ", __FILE__, __LINE__); printf(__VA_ARGS__); printf("\n"); } } while (0)

static uint32_t lcg_state = 2468;
static uint32_t lcg(void) { lcg_state = lcg_state * 1664525u + 1013904223u; return lcg_state >> 8; }

// A rows (k = 0..3) in v8, v10, v12, v14; B rows in v16..v22; scales in v2 (rows), v3 (cols)
static uint8_t a_mem[4][MAX_TE] __attribute__((aligned(64)));
static uint8_t b_mem[4][MAX_TE] __attribute__((aligned(64)));
static uint8_t sa_mem[MAX_TE] __attribute__((aligned(64)));
static uint8_t sb_mem[MAX_TE] __attribute__((aligned(64)));
static uint32_t c_init[MAX_TE][MAX_TE] __attribute__((aligned(64)));
static uint32_t c_mem[MAX_TE][MAX_TE] __attribute__((aligned(64)));
static uint32_t c_ref[MAX_TE][MAX_TE];

#define E4M3_ONE 0x38
#define E5M2_ONE 0x3c

static uint32_t f2u(float f) { uint32_t u; memcpy(&u, &f, 4); return u; }
static float u2f(uint32_t u) { float f; memcpy(&f, &u, 4); return f; }
static double pow2d(int e) {  // 2^e for -1022 <= e <= 1023
  uint64_t u = (uint64_t)(e + 1023) << 52; double d; memcpy(&d, &u, 8); return d;
}

static double fp8_to_double(uint8_t v, int e5m2) {
  int ebits = e5m2 ? 5 : 4, mbits = e5m2 ? 2 : 3, bias = e5m2 ? 15 : 7;
  int sign = v >> 7, e = (v >> mbits) & ((1 << ebits) - 1), m = v & ((1 << mbits) - 1);
  double x = e ? (double)(m | (1 << mbits)) * pow2d(e - bias - mbits)
               : (double)m * pow2d(1 - bias - mbits);
  return sign ? -x : x;
}

// One FMA step of the reference (finite, in-range operands only)
static uint32_t ref_step(uint32_t acc, uint8_t a, int a5, uint8_t sa, uint8_t b, int b5, uint8_t sb) {
  double p = fp8_to_double(a, a5) * pow2d(sa - 127) * fp8_to_double(b, b5) * pow2d(sb - 127);
  volatile double s = (double)u2f(acc) + p;   // exact for the tested ranges
  return f2u((float)s);                        // the one rounding (RNE)
}

static void load_tile0_rows(size_t te) {
  vme_vsettnt_e32w1(te);
  for (size_t r = 0; r < te; r++) {
    asm volatile("vle32.v v24, (%0)" : : "r"(c_init[r]) : "memory");
    VME_VTMV_T_V(vme_tss(0, VME_TSS_ROW, r), 24);
  }
}
static void store_tile_rows(size_t t, size_t te) {
  for (size_t r = 0; r < te; r++) {
    vme_vsettnt_e32w1(te);
    VME_VTMV_V_T(24, vme_tss(t, VME_TSS_ROW, r));
    asm volatile("vse32.v v24, (%0)" : : "r"(c_mem[r]) : "memory");
  }
}
static void load_vregs(size_t te) {
  asm volatile("vsetvli zero, %0, e8, m1, ta, ma" : : "r"(te));
  asm volatile("vle8.v v8,  (%0)" : : "r"(a_mem[0]) : "memory");
  asm volatile("vle8.v v10, (%0)" : : "r"(a_mem[1]) : "memory");
  asm volatile("vle8.v v12, (%0)" : : "r"(a_mem[2]) : "memory");
  asm volatile("vle8.v v14, (%0)" : : "r"(a_mem[3]) : "memory");
  asm volatile("vle8.v v16, (%0)" : : "r"(b_mem[0]) : "memory");
  asm volatile("vle8.v v18, (%0)" : : "r"(b_mem[1]) : "memory");
  asm volatile("vle8.v v20, (%0)" : : "r"(b_mem[2]) : "memory");
  asm volatile("vle8.v v22, (%0)" : : "r"(b_mem[3]) : "memory");
  asm volatile("vle8.v v2,  (%0)" : : "r"(sa_mem) : "memory");
  asm volatile("vle8.v v3,  (%0)" : : "r"(sb_mem) : "memory");
}
// e8w4 config with B's format (altfmt) and tm/tn/tk
static void config_e8w4(int b5, size_t tm, size_t tn, size_t tk) {
  if (b5) vme_vsettnt_e8w4_alt(tn); else vme_vsettnt_e8w4(tn);
  vme_vsettm(tm);
  vme_vsettk(tk);
}
static void mm_tile0(int a5) {
  if (a5) VME_MM_E5_E4(0, 8, 16); else VME_MM_E4_E4(0, 8, 16);
}

static void ref_mm(size_t tm, size_t tn, size_t tk, int a5, int b5, int scaled) {
  for (size_t i = 0; i < MAX_TE; i++)
    for (size_t j = 0; j < MAX_TE; j++) c_ref[i][j] = c_init[i][j];
  for (size_t i = 0; i < tm; i++)
    for (size_t j = 0; j < tn; j++)
      for (size_t k = 0; k < tk; k++)
        c_ref[i][j] = ref_step(c_ref[i][j], a_mem[k][i], a5, scaled ? sa_mem[i] : 127,
                               b_mem[k][j], b5, scaled ? sb_mem[j] : 127);
}

// compares the tm x tn body (the tail is agnostic)
static int compare(const char* name, size_t tm, size_t tn) {
  int exact = 0, total = 0, shown = 0;
  for (size_t i = 0; i < tm; i++)
    for (size_t j = 0; j < tn; j++) {
      total++;
      if (c_mem[i][j] == c_ref[i][j]) exact++;
      else if (shown++ < 4) CHECK(0, "%s: C[%lu][%lu] = %08x, expected %08x", name, i, j, c_mem[i][j], c_ref[i][j]);
    }
  printf("%s: %d/%d bit-exact\n", name, exact, total);
  return exact == total;
}

static void random_operands(size_t te) {
  for (int k = 0; k < 4; k++)
    for (size_t i = 0; i < te; i++) {
      a_mem[k][i] = lcg() & 0xbf;  // finite, moderate magnitudes (top exponent bit clear)
      b_mem[k][i] = lcg() & 0xbf;
    }
  for (size_t i = 0; i < te; i++)
    for (size_t j = 0; j < te; j++)
      c_init[i][j] = f2u((float)((int)(lcg() & 0xff) - 128) / 16.0f);
}
static void random_scales(size_t te) {  // 2^-4 .. 2^4
  for (size_t i = 0; i < te; i++) { sa_mem[i] = 123 + lcg() % 9; sb_mem[i] = 123 + lcg() % 9; }
}

// Random MXFP8 tile: tile-0 scales loaded with vtscale, all four format pairs
static void test_scaled_random(size_t te) {
  static const char* names[4] = {"scaled e4m3.e4m3", "scaled e4m3.e5m2", "scaled e5m2.e4m3", "scaled e5m2.e5m2"};
  for (int v = 0; v < 4; v++) {
    int a5 = v >> 1, b5 = v & 1;
    size_t tm = te, tn = te - 1, tk = 4;
    random_operands(te);
    random_scales(te);
    load_tile0_rows(te);
    load_vregs(te);
    config_e8w4(b5, tm, tn, tk);
    // index fields are ignored: use nonzero ones
    VME_VTSCALE(vme_tss(0, VME_TSS_ROW, 5), 2);
    VME_VTSCALE(vme_tss(0, VME_TSS_COL, 3), 3);
    mm_tile0(a5);
    store_tile_rows(0, te);
    ref_mm(tm, tn, tk, a5, b5, 1);
    compare(names[v], tm, tn);
  }
}

// Scales of another tile don't apply; vtzero resets a tile's scales to 1.0
static void test_tiles_and_vtzero(size_t te) {
  size_t tm = te, tn = te, tk = 4;
  random_operands(te);
  random_scales(te);
  load_tile0_rows(te);
  load_vregs(te);
  config_e8w4(0, tm, tn, tk);
  VME_VTZERO(0);                     // tile 0: zero, scales 1.0
  VME_VTSCALE(vme_tss(1, VME_TSS_ROW, 0), 2);  // tile 1 only
  VME_VTSCALE(vme_tss(1, VME_TSS_COL, 0), 3);
  mm_tile0(0);
  store_tile_rows(0, te);
  for (size_t i = 0; i < te; i++) for (size_t j = 0; j < te; j++) c_init[i][j] = 0;
  ref_mm(tm, tn, tk, 0, 0, 0);
  compare("tile 1 scales don't affect tile 0", tm, tn);

  // tile 1 does use them (vtzero first: it would reset them, so scale after)
  config_e8w4(0, tm, tn, tk);
  VME_VTZERO(1);
  VME_VTSCALE(vme_tss(1, VME_TSS_ROW, 0), 2);
  VME_VTSCALE(vme_tss(1, VME_TSS_COL, 0), 3);
  VME_MM_E4_E4(1, 8, 16);
  store_tile_rows(1, te);
  ref_mm(tm, tn, tk, 0, 0, 1);
  compare("tile 1 scaled", tm, tn);

  // scale tile 0, then vtzero it: back to 1.0
  load_vregs(te);
  config_e8w4(0, tm, tn, tk);
  VME_VTSCALE(vme_tss(0, VME_TSS_ROW, 0), 2);
  VME_VTSCALE(vme_tss(0, VME_TSS_COL, 0), 3);
  VME_VTZERO(0);
  mm_tile0(0);
  store_tile_rows(0, te);
  ref_mm(tm, tn, tk, 0, 0, 0);
  compare("vtzero resets scales", tm, tn);
}

// Edge cases with 1.0 x 1.0 operands, tk = 1, zero accumulator
static void test_edges(size_t te) {
  size_t tm = te, tn = te, tk = 1;
  for (size_t i = 0; i < te; i++) { a_mem[0][i] = E4M3_ONE; b_mem[0][i] = E4M3_ONE; sa_mem[i] = 127; sb_mem[i] = 127; }
  sa_mem[0] = 254; sb_mem[0] = 254;  // C[0][0]: 2^254 -> +inf
  sa_mem[1] = 0;   sb_mem[1] = 0;    // C[1][1]: 2^-254 -> +0
  sa_mem[2] = 57;  sb_mem[2] = 57;   // C[2][2]: 2^-140, an FP32 subnormal
  sa_mem[3] = 0xFF;                  // row 3: NaN
  sb_mem[4] = 0xFF;                  // column 4: NaN
  sa_mem[5] = 200; sb_mem[5] = 54;   // C[5][5]: 2^(200+54-254) = 1.0
  for (size_t i = 0; i < te; i++) for (size_t j = 0; j < te; j++) c_init[i][j] = 0;
  load_tile0_rows(te);
  load_vregs(te);
  config_e8w4(0, tm, tn, tk);
  VME_VTSCALE(vme_tss(0, VME_TSS_ROW, 0), 2);
  VME_VTSCALE(vme_tss(0, VME_TSS_COL, 0), 3);
  mm_tile0(0);
  store_tile_rows(0, te);
  CHECK(c_mem[0][0] == 0x7f800000, "overflow: C[0][0] = %08x, expected +inf", c_mem[0][0]);
  CHECK(c_mem[1][1] == 0x00000000, "underflow: C[1][1] = %08x, expected +0", c_mem[1][1]);
  CHECK(c_mem[2][2] == 0x00000200, "subnormal: C[2][2] = %08x, expected 2^-140 = 00000200", c_mem[2][2]);
  CHECK(c_mem[5][5] == 0x3f800000, "product scale: C[5][5] = %08x, expected 1.0", c_mem[5][5]);
  int nan_ok = 1;
  for (size_t j = 0; j < te; j++) nan_ok &= (c_mem[3][j] & 0x7fffffff) > 0x7f800000;
  for (size_t i = 0; i < te; i++) nan_ok &= (c_mem[i][4] & 0x7fffffff) > 0x7f800000;
  CHECK(nan_ok, "e8m0 0xFF scale: row 3 and column 4 must be NaN");
  CHECK(c_mem[6][6] == 0x3f800000 && c_mem[6][7] == 0x3f800000, "unscaled: C[6][6..7] = %08x %08x, expected 1.0",
        c_mem[6][6], c_mem[6][7]);
  printf("edges: done\n");
}

int main(void) {
  size_t te;
  asm volatile("csrr %0, vlenb" : "=r"(te));  // TE = VLEN/8 on Saturn's OPU
  printf("TE (tile edge) = %lu\n", te);
  test_scaled_random(te);
  test_tiles_and_vtzero(te);
  test_edges(te);
  if (failures) { printf("FAILED (%d)\n", failures); return 1; }
  printf("PASSED\n");
  return 0;
}
