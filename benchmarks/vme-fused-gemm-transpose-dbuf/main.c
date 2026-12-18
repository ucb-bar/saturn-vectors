// vme-fused-gemm-transpose-dbuf: double-buffered vme-fused-lm2-gemm-transpose.
//
// Same fused computation (signed int8 GEMM, transposed A, per-output-column
// bias added at readout), restructured to overlap the K loop with the readout.
// The OPU's MRF is banked by tile and sf.vtmv.v.t issues from its own
// sequencer, so a tile can be read out while sf.mm accumulates into another.
//
// C is computed in 2TE x TE blocks, each accumulated in a vertically stacked
// tile pair -- (mt0, mt4) or (mt8, mt12), alternating per block -- and each
// block's K loop is software-pipelined with the readout of the previous block
// from the other pair: in readout slots between sf.mm's, a few of the previous
// block's tile rows are moved out (sf.vtmv.v.t), bias-added and stored. The
// _g<n> variants place a slot every n k-steps (_g0: after every sf.mm).
//
// sf.mm, sf.vtmv.v.t and vadd.vv share one in-order issue queue, so the
// readout rows go right behind each sf.mm, where they can start while it
// accumulates. sf.mm needs the e8w4 matrix type and sf.vtmv.v.t e32w1, so each
// readout slot switches there and back (sf.msetmtype clears tm/tk, so going
// back to e8w4 re-sets them).
//
// Registers (all 32, as in vme_gemm.h):
//   e8w4 operands, rows k0..k0+3:  A, upper tile -> v0, v2, v4, v6     (vs2 = v0)
//                                  A, lower tile -> v8, v10, v12, v14  (vs2 = v8)
//                                  B             -> v16, v18, v20, v22 (vs1 = v16)
//   e32w1 readout:                 tile row      -> v24 (LMUL=4)
//                                  bias slice    -> v28 (LMUL=4), loaded once per
//                                  block since both of its tiles share columns
//
// The _asm variants run the K loop as hand-scheduled asm. The kbias variants
// instead fold the bias into the matmul as an extra k-step, so the readout is
// just move + store, in two chains (v24, v28); their bias must fit in 16 bits,
// and its int8 digit rows are prepared once, outside the timed calls.
// The kbias_ilv variants also give each sf.mm its own readout slot, so a k-step
// can hide twice the rows.
//
// Also runs, for comparison: the original vme_gemm_2x2_bias (k4), and the
// 2x1 blocking without the software pipelining (one tile pair, readout after
// each block's K loop).
//
// C[m][n] = c_bias[n] + sum_k At[k][m] * B[k][n]        (signed int8 x int8 -> int32)

#include "vme_gemm.h"
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <riscv_vector.h>

#ifndef M_BLOCKS
#define M_BLOCKS 2      // M = M_BLOCKS * 2 * TE
#endif
#ifndef N_BLOCKS
#define N_BLOCKS 2      // N = N_BLOCKS * 2 * TE
#endif
#ifndef K_DIM
#define K_DIM 32        // max K swept
#endif
#ifndef K_SWEEP_MIN
#define K_SWEEP_MIN 4
#endif
#ifndef K_SWEEP_STEP
#define K_SWEEP_STEP 4
#endif
#ifndef MAX_TE
#define MAX_TE 64
#endif
#define MAX_M (M_BLOCKS * 2 * MAX_TE)
#define MAX_N (N_BLOCKS * 2 * MAX_TE)
// K values swept: K_SWEEP_MIN..K_DIM step K_SWEEP_STEP, or an explicit
// ascending list, e.g. -DK_SWEEP_LIST=16,32,64,128 -DK_DIM=128
#ifdef K_SWEEP_LIST
static const size_t k_sweep[] = { K_SWEEP_LIST };
#define N_SWEEP (sizeof(k_sweep) / sizeof(k_sweep[0]))
#define SWEEP_K(s) k_sweep[s]
#else
#define N_SWEEP ((K_DIM - K_SWEEP_MIN) / K_SWEEP_STEP + 1)
#define SWEEP_K(s) ((size_t)K_SWEEP_MIN + (s) * K_SWEEP_STEP)
#endif

// vme-fused-lm2-gemm-transpose's k4 kernel, unchanged: all four tiles
// accumulate a 2TE x 2TE block, then the block is read out.
static void vme_gemm_2x2_bias(uint32_t* c, const uint8_t* at, const uint8_t* b,
                               const int32_t* bias, size_t M, size_t N, size_t K, size_t te) {
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += 2 * te) {
      vme_vsettnt_e8w4_alt(te);
      vme_vsettm(te);
      VME_VTZERO(0); VME_VTZERO(1); VME_VTZERO(2); VME_VTZERO(3);
      size_t k0 = 0;
      const uint8_t* a0 = at + m0;
      const uint8_t* bb = b + n0;
      vme_vsettk(4);
      while (K - k0 > 4) {
        vme_load_k4(a0, a0 + te, bb, bb + te, M, N, 4);
        VME_MM_S_S(0, 0, 16); VME_MM_S_S(1, 0, 24);
        VME_MM_S_S(2, 8, 16); VME_MM_S_S(3, 8, 24);
        a0 += 4 * M;
        bb += 4 * N;
        k0 += 4;
      }
      {
        size_t kk = K - k0;
        vme_load_k4(a0, a0 + te, bb, bb + te, M, N, kk);
        vme_vsettk(kk);
        VME_MM_S_S(0, 0, 16); VME_MM_S_S(1, 0, 24);
        VME_MM_S_S(2, 8, 16); VME_MM_S_S(3, 8, 24);
      }
      vme_vsettnt_e32w1(te);
      // C row pointers bumped per row and the tile pairs unrolled: recomputing
      // each tile row's address made this loop scalar-issue bound
      uint32_t* d0 = c + m0 * N + n0;  // tiles 0, 1: C rows m0..
      uint32_t* d2 = d0 + te * N;      // tiles 2, 3: C rows m0+te..
      for (size_t r = 0; r < te; r++, d0 += N, d2 += N) {
        VME_VTMV_V_T(16, vme_tss(0, VME_TSS_ROW, r));
        VME_VTMV_V_T(20, vme_tss(1, VME_TSS_ROW, r));
        asm volatile("vle32.v v24, (%0)" : : "r"(bias + n0) : "memory");
        asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0 + te) : "memory");
        asm volatile("vadd.vv v16, v16, v24");
        asm volatile("vadd.vv v20, v20, v28");
        asm volatile("vse32.v v16, (%0)" : : "r"(d0) : "memory");
        asm volatile("vse32.v v20, (%0)" : : "r"(d0 + te) : "memory");
        VME_VTMV_V_T(16, vme_tss(2, VME_TSS_ROW, r));
        VME_VTMV_V_T(20, vme_tss(3, VME_TSS_ROW, r));
        asm volatile("vle32.v v24, (%0)" : : "r"(bias + n0) : "memory");
        asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0 + te) : "memory");
        asm volatile("vadd.vv v16, v16, v24");
        asm volatile("vadd.vv v20, v20, v28");
        asm volatile("vse32.v v16, (%0)" : : "r"(d2) : "memory");
        asm volatile("vse32.v v20, (%0)" : : "r"(d2 + te) : "memory");
      }
    }
  }
  VME_VTDISCARD();
}

// ---------------------------------------------------------------------------
// 2TE x TE blocks

// Matrix type tracking, so a type is only re-established when it changed:
// CFG_MV is e32w1 (tile moves and the e32 bias add/store), 1..4 is e8w4 with
// that tk, and CFG_NONE is unknown (kernel entry).
#define CFG_NONE (-1)
#define CFG_MV   0

static inline void cfg_mm(int* cfg, size_t te, size_t kk) {
  if (*cfg <= CFG_MV) {
    // altfmt=1 makes B's sf.mm.s.s read signed (plain e8w4 leaves B unsigned)
    vme_vsettnt_e8w4_alt(te);
    vme_vsettm(te);
    vme_vsettk(kk);
  } else if (*cfg != (int)kk) {
    vme_vsettk(kk);
  }
  *cfg = (int)kk;
}

static inline void cfg_mv(int* cfg, size_t te) {
  if (*cfg != CFG_MV) vme_vsettnt_e32w1(te);
  *cfg = CFG_MV;
}

// The block being read out: rows 0..te-1 come from its upper tile, te..2te-1
// from the lower one, and row r lands in C row m0 + r. The next row's TSS and
// C address are kept and stepped per row, so a row costs a few scalar
// instructions next to its three vector ones (the frontend, not the OPU, is
// what limits the software-pipelined loop).
typedef struct {
  uint32_t* dst;     // C row of the next row to read out
  size_t tss;        // its TSS
  size_t tss_lower;  // TSS of the lower tile's row 0
  size_t left;       // rows still to read out (0: done)
} drain_t;

static inline void drain_start(drain_t* d, uint32_t* c, size_t tile, size_t te) {
  d->dst = c;
  d->tss = vme_tss(tile, VME_TSS_ROW, 0);
  d->tss_lower = vme_tss(tile + 1, VME_TSS_ROW, 0);
  d->left = 2 * te;
}

// Reads out up to n more rows of d's block (under e32w1): tile row -> v24,
// add the block's bias slice in v28, store.
static inline __attribute__((always_inline)) void drain_rows(drain_t* d, size_t n, size_t N, size_t te) {
  size_t stop = d->left > n ? d->left - n : 0;
  while (d->left > stop) {
    if (d->left == te) d->tss = d->tss_lower;
    VME_VTMV_V_T(24, d->tss);
    asm volatile("vadd.vv v24, v24, v28");
    asm volatile("vse32.v v24, (%0)" : : "r"(d->dst) : "memory");
    d->tss++;
    d->dst += N;
    d->left--;
  }
}

// Rows k0..k0+kk-1 of A (upper and lower tile slices) and B; the fourth
// operand window (v24..v31) stays free for the readout.
static inline void load_k_2x1(const uint8_t* a0, const uint8_t* a1, const uint8_t* bb,
                              size_t lda, size_t ldb, size_t kk) {
  VME_LOAD_ROW("v0", a0); VME_LOAD_ROW("v8", a1); VME_LOAD_ROW("v16", bb);
  if (kk > 1) { VME_LOAD_ROW("v2", a0 + lda);   VME_LOAD_ROW("v10", a1 + lda);   VME_LOAD_ROW("v18", bb + ldb); }
  if (kk > 2) { VME_LOAD_ROW("v4", a0 + 2*lda); VME_LOAD_ROW("v12", a1 + 2*lda); VME_LOAD_ROW("v20", bb + 2*ldb); }
  if (kk > 3) { VME_LOAD_ROW("v6", a0 + 3*lda); VME_LOAD_ROW("v14", a1 + 3*lda); VME_LOAD_ROW("v22", bb + 3*ldb); }
}

// Accumulates the 2te x te block at (m0, n0) into tile pair `pair` (tiles
// 2*pair, 2*pair+1), reading out `per` rows of d's block in each readout slot:
// after every sf.mm when g == 0, else after the second sf.mm of every g-th
// k-step (and the last). Each slot costs an e32w1/e8w4 round trip of matrix
// type switches, which Shuttle serializes, so fewer, larger slots trade
// overlap for fewer switches.
// `pair` must be a constant: the tile is part of the sf.mm/sf.vtzero encodings.
static inline __attribute__((always_inline)) void
block_2x1(int pair, const uint8_t* at, const uint8_t* b, size_t m0, size_t n0,
          size_t M, size_t N, size_t K, size_t te, size_t per, size_t g, int* cfg, drain_t* d) {
  const uint8_t* a0 = at + m0;
  const uint8_t* a1 = at + m0 + te;
  const uint8_t* bb = b + n0;
  // sf.vtzero.t needs tm, so it runs under e8w4; it waits in hardware for any
  // older readout of the pair (the block before last) to finish
  cfg_mm(cfg, te, K < 4 ? K : 4);
  if (pair) { VME_VTZERO(2); VME_VTZERO(3); } else { VME_VTZERO(0); VME_VTZERO(1); }
  load_k_2x1(a0, a1, bb, M, N, K < 4 ? K : 4);
  for (size_t k0 = 0, s = 0; k0 < K; k0 += 4, s++) {
    size_t kk = K - k0 < 4 ? K - k0 : 4;
    cfg_mm(cfg, te, kk);
    if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
    if (g == 0 && d->left) {
      cfg_mv(cfg, te);
      drain_rows(d, per, N, te);
      cfg_mm(cfg, te, kk);
    }
    if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
    // The next k-step's operands go out ahead of the readout slot, so they are
    // in flight (waiting only on this k-step's sf.mm reads) while the slot's
    // type switches and readouts go through the in-order frontend.
    a0 += 4 * M;
    a1 += 4 * M;
    bb += 4 * N;
    if (k0 + 4 < K) load_k_2x1(a0, a1, bb, M, N, K - k0 - 4 < 4 ? K - k0 - 4 : 4);
    if (d->left && (g == 0 || (s + 1) % g == 0 || k0 + 4 >= K)) {
      cfg_mv(cfg, te);
      drain_rows(d, per, N, te);
    }
  }
}

// Software-pipelined: block j's K loop accumulates into one tile pair while
// block j-1 is read out of the other, in readout slots every g k-steps (g == 0:
// after every sf.mm). Inlined into each _g<n> variant so g is a constant.
static inline __attribute__((always_inline)) void gemm_2x1_bias_dbuf(uint32_t* c, const uint8_t* at, const uint8_t* b,
                               const int32_t* bias, size_t M, size_t N, size_t K, size_t te, size_t g) {
  size_t nk = (K + 3) / 4;                                // k-steps per block, two sf.mm each
  size_t slots = g == 0 ? 2 * nk : (nk + g - 1) / g;      // readout slots per block
  size_t per = (2 * te + slots - 1) / slots;              // so the slots cover 2*te rows
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };        // nothing to read out during the first block
  size_t blk = 0;
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te, blk++) {
      if (blk & 1) block_2x1(1, at, b, m0, n0, M, N, K, te, per, g, &cfg, &d);
      else         block_2x1(0, at, b, m0, n0, M, N, K, te, per, g, &cfg, &d);
      // finish the previous block (if the slots didn't), then read this one
      // out during the next block's K loop
      cfg_mv(&cfg, te);
      drain_rows(&d, 2 * te, N, te);
      asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0) : "memory");
      drain_start(&d, c + m0 * N + n0, 2 * (blk & 1), te);
    }
  }
  cfg_mv(&cfg, te);
  drain_rows(&d, 2 * te, N, te);
  VME_VTDISCARD();
}

#define DBUF_VARIANT(g)                                                                          \
  static void vme_gemm_2x1_bias_dbuf_g##g(uint32_t* c, const uint8_t* at, const uint8_t* b,      \
                                          const int32_t* bias, size_t M, size_t N, size_t K, size_t te) { \
    gemm_2x1_bias_dbuf(c, at, b, bias, M, N, K, te, g);                                          \
  }
DBUF_VARIANT(0)
DBUF_VARIANT(1)
DBUF_VARIANT(2)
DBUF_VARIANT(4)

// The same blocks and readout without the software pipelining: every block
// uses tiles 0/1 and is read out right after its own K loop.
static void vme_gemm_2x1_bias(uint32_t* c, const uint8_t* at, const uint8_t* b,
                              const int32_t* bias, size_t M, size_t N, size_t K, size_t te) {
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te) {
      block_2x1(0, at, b, m0, n0, M, N, K, te, 0, 0, &cfg, &d);
      cfg_mv(&cfg, te);
      asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0) : "memory");
      drain_start(&d, c + m0 * N + n0, 0, te);
      drain_rows(&d, 2 * te, N, te);
    }
  }
  VME_VTDISCARD();
}

// ---------------------------------------------------------------------------
// Hand-scheduled K loop. The C versions above run at about one instruction per
// cycle, limited by Shuttle's issue rate (vector ops only issue in lane 0) and
// by stalls on address arithmetic computed right before its load; here each
// full k-step is one asm block with its address updates scheduled ahead.

// sf.msetmtypei (sf.msetmtype with the type in the immediate, so no registers):
// e32w1 for the readout, e8w4 with altfmt (B signed) for sf.mm. Each is issued
// twice, as vme.h's vme_vsettnt_* do, so vlmul is derived for the new SEW.
#define VME_MSETMTYPEI_E32W1 "0x88407057 | (1 << 15) | (2 << 23)"
#define VME_MSETMTYPEI_E8W4A "0x88407057 | (3 << 15) | (1 << 28)"

// An operand row load in the asm k-steps: vle8.v VREG, (%[PTR]).
// -DVME_NO_OPERAND_LOADS makes it a nop -- the sf.mm's then reuse stale rows, so
// results are wrong (build with -DVERIFY=0): only for measuring what the operand
// loads' share of the vector memory port costs, with the instruction count kept.
#ifdef VME_NO_OPERAND_LOADS
#define OPLD(VREG, PTR) "nop\n\t"
#else
#define OPLD(VREG, PTR) "vle8.v " VREG ", (%[" PTR "])\n\t"
#endif

// -DVME_TK=2: the hand-scheduled k-steps below (DBUF_ASM_STEP_, and the bias
// asm/dbuf asm and kbias asm/dbuf asm kernels built on it) take 2 rows of K per
// sf.mm instead of 4: half the cycles per sf.mm, twice the sf.mm's and steps. The
// kbias bias step stays tk = 4 (four digit rows), so each such k-step first
// re-sets tk. The C kernels and the ilv kernels always use tk = 4.
#ifndef VME_TK
#define VME_TK 4
#endif
#if VME_TK == 4
#define ASM_TK_SET ""
#define ASM_OPERAND_LOADS                                                                      \
    OPLD("v0", "pa0")  "add %[t0], %[pa0], %[lda]\n\t"                               \
    OPLD("v8", "pa1")  "add %[t1], %[pa1], %[lda]\n\t"                               \
    OPLD("v16", "pb")  "add %[t2], %[pb], %[ldb]\n\t"                                \
    OPLD("v2", "t0")   "add %[t0], %[pa0], %[lda2]\n\t"                              \
    OPLD("v10", "t1")  "add %[t1], %[pa1], %[lda2]\n\t"                              \
    OPLD("v18", "t2")  "add %[t2], %[pb], %[ldb2]\n\t"                               \
    OPLD("v4", "t0")   "add %[t0], %[pa0], %[lda3]\n\t"                              \
    OPLD("v12", "t1")  "add %[t1], %[pa1], %[lda3]\n\t"                              \
    OPLD("v20", "t2")  "add %[t2], %[pb], %[ldb3]\n\t"                               \
    OPLD("v6", "t0")   "add %[pa0], %[pa0], %[lda4]\n\t"                             \
    OPLD("v14", "t1")  "add %[pa1], %[pa1], %[lda4]\n\t"                             \
    OPLD("v22", "t2")  "add %[pb], %[pb], %[ldb4]\n\t"
#elif VME_TK == 2
#define ASM_TK_SET ".insn r 0x57, 7, 0x44, x0, %[tkn], x2\n\t"   /* sf.msettk 2 (after a bias step) */
#define ASM_OPERAND_LOADS                                                                      \
    OPLD("v0", "pa0")  "add %[t0], %[pa0], %[lda]\n\t"                               \
    OPLD("v8", "pa1")  "add %[t1], %[pa1], %[lda]\n\t"                               \
    OPLD("v16", "pb")  "add %[t2], %[pb], %[ldb]\n\t"                                \
    OPLD("v2", "t0")   "add %[pa0], %[pa0], %[lda2]\n\t"                             \
    OPLD("v10", "t1")  "add %[pa1], %[pa1], %[lda2]\n\t"                             \
    OPLD("v18", "t2")  "add %[pb], %[pb], %[ldb2]\n\t"
#else
#error "VME_TK must be 2 or 4"
#endif
// row-pointer step of one k-step (lda4/ldb4 or lda2/ldb2)
#define LD_TK(ld4, ld2) (VME_TK == 4 ? (ld4) : (ld2))

// One full k-step of a 2te x te block, entered and left under e8w4 (tm = tn =
// te, tk = VME_TK) with this k-step's operands already loaded:
//  - sf.mm into the upper and lower tiles (UP/DN: their rd encodings);
//  - the next k-step's 12 operand rows, from row-0 pointers pa0/pa1/pb that
//    then step 4 rows. Each address add is two or more instructions ahead of
//    its load, and loads alternate with scalar ops so a load (lane 0) and an
//    add (lane 1) can issue together;
//  - a readout slot: rows d->left down to stop of the block being drained,
//    under e32w1, skipped (with its type switches) when there are none. ROWS
//    is the slot's row loop: DBUF_ASM_ROWS_BIAS_ADD or DBUF_ASM_ROWS_PAIRS.
#define DBUF_ASM_STEP_(UP, DN, ROWS)                                                           \
  asm volatile(                                                                                \
    ".insn r 0x77, 0, 0x79, " UP ", x16, x0\n\t"                                              \
    ".insn r 0x77, 0, 0x79, " DN ", x16, x8\n\t"                                              \
    ASM_TK_SET                                                                                 \
    ASM_OPERAND_LOADS                                                                          \
    "bgeu %[stop], %[left], 3f\n\t"                                                            \
    ".insn 4, " VME_MSETMTYPEI_E32W1 "\n\t"                                                    \
    ".insn 4, " VME_MSETMTYPEI_E32W1 "\n\t"                                                    \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    ROWS                                                                                       \
    ".insn 4, " VME_MSETMTYPEI_E8W4A "\n\t"                                                    \
    ".insn 4, " VME_MSETMTYPEI_E8W4A "\n\t"                                                    \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    ".insn r 0x57, 7, 0x44, x0, %[te], x1\n\t"                    /* sf.msettm te */          \
    ".insn r 0x57, 7, 0x44, x0, %[tkn], x2\n\t"                   /* sf.msettk tk */          \
    "3:"                                                                                       \
    : [pa0] "+r"(pa0), [pa1] "+r"(pa1), [pb] "+r"(pb),                                        \
      [dst] "+r"(d->dst), [tss] "+r"(d->tss), [left] "+r"(d->left),                            \
      [t0] "=&r"(t0), [t1] "=&r"(t1), [t2] "=&r"(t2)                                           \
    : [lda] "r"(lda), [lda2] "r"(lda2), [lda3] "r"(lda3), [lda4] "r"(lda4),                    \
      [ldb] "r"(ldb), [ldb2] "r"(ldb2), [ldb3] "r"(ldb3), [ldb4] "r"(ldb4),                    \
      [stop] "r"(stop), [te] "r"(te), [tssl] "r"(d->tss_lower), [nst] "r"(nst),               \
      [tkn] "r"(tkn)                                                                           \
    : "memory")

// One row per iteration: tile row -> v24, add the bias slice in v28, store
#define DBUF_ASM_ROWS_BIAS_ADD                                                                 \
    "1: bne %[left], %[te], 2f\n\t"                                                            \
    "mv %[tss], %[tssl]\n\t"                                      /* lower tile's row 0 */    \
    "2: .insn r 0x57, 6, 0x21, x24, %[tss], x31\n\t"              /* sf.vtmv.v.t v24 */       \
    "addi %[tss], %[tss], 1\n\t"                                                               \
    "vadd.vv v24, v24, v28\n\t"                                                                \
    "addi %[left], %[left], -1\n\t"                                                            \
    "vse32.v v24, (%[dst])\n\t"                                                                \
    "add %[dst], %[dst], %[nst]\n\t"                                                           \
    "bltu %[stop], %[left], 1b\n\t"

// Two rows per iteration with the bias already in the tile: rows to v24 and
// v28 (two chains, so the next row's move doesn't wait for this row's store),
// then stored. Needs left - stop and te even.
#define DBUF_ASM_ROWS_PAIRS                                                                    \
    "1: bne %[left], %[te], 2f\n\t"                                                            \
    "mv %[tss], %[tssl]\n\t"                                      /* lower tile's row 0 */    \
    "2: .insn r 0x57, 6, 0x21, x24, %[tss], x31\n\t"              /* sf.vtmv.v.t v24 */       \
    "addi %[t0], %[tss], 1\n\t"                                                                \
    "addi %[tss], %[tss], 2\n\t"                                                               \
    ".insn r 0x57, 6, 0x21, x28, %[t0], x31\n\t"                  /* sf.vtmv.v.t v28 */       \
    "add %[t1], %[dst], %[nst]\n\t"                                                            \
    "vse32.v v24, (%[dst])\n\t"                                                                \
    "addi %[left], %[left], -2\n\t"                                                            \
    "vse32.v v28, (%[t1])\n\t"                                                                 \
    "add %[dst], %[t1], %[nst]\n\t"                                                            \
    "bltu %[stop], %[left], 1b\n\t"

#define DBUF_ASM_STEP(UP, DN) DBUF_ASM_STEP_(UP, DN, DBUF_ASM_ROWS_BIAS_ADD)
#define KBIAS_ASM_STEP(UP, DN) DBUF_ASM_STEP_(UP, DN, DBUF_ASM_ROWS_PAIRS)

// block_2x1 with a readout slot of `per` rows after every g-th k-step (and the
// last), and every k-step whose successor is also a full tk = 4 done by
// DBUF_ASM_STEP; the last one or two k-steps (whose next operands are partial,
// or don't exist) take the C path. `pair` and g must be constants.
static inline __attribute__((always_inline)) void
block_2x1_asm(int pair, const uint8_t* at, const uint8_t* b, size_t m0, size_t n0,
              size_t M, size_t N, size_t K, size_t te, size_t per, size_t g, int* cfg, drain_t* d) {
  const uint8_t* pa0 = at + m0;
  const uint8_t* pa1 = at + m0 + te;
  const uint8_t* pb = b + n0;
  size_t lda = M, lda2 = 2 * M, lda3 = 3 * M, lda4 = 4 * M;
  size_t ldb = N, ldb2 = 2 * N, ldb3 = 3 * N, ldb4 = 4 * N;
  size_t nst = N * sizeof(uint32_t), tkn = VME_TK, t0, t1, t2;
  cfg_mm(cfg, te, K < VME_TK ? K : VME_TK);
  if (pair) { VME_VTZERO(2); VME_VTZERO(3); } else { VME_VTZERO(0); VME_VTZERO(1); }
  load_k_2x1(pa0, pa1, pb, M, N, K < VME_TK ? K : VME_TK);
  pa0 += LD_TK(lda4, lda2);
  pa1 += LD_TK(lda4, lda2);
  pb += LD_TK(ldb4, ldb2);
  size_t k0 = 0, s = 0;
  for (; k0 + 2 * VME_TK <= K; k0 += VME_TK, s++) {
    // stop == left skips the step's slot, type switches included
    size_t stop = d->left;
    if ((s + 1) % g == 0) stop = d->left > per ? d->left - per : 0;
    if (pair) DBUF_ASM_STEP("x17", "x25"); else DBUF_ASM_STEP("x1", "x9");
  }
  *cfg = VME_TK;  // the asm steps leave e8w4 with tk = VME_TK
  for (; k0 < K; k0 += VME_TK, s++) {
    size_t kk = K - k0 < VME_TK ? K - k0 : VME_TK;
    cfg_mm(cfg, te, kk);
    if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
    if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
    if (k0 + VME_TK < K) {
      load_k_2x1(pa0, pa1, pb, M, N, K - k0 - VME_TK < VME_TK ? K - k0 - VME_TK : VME_TK);
      pa0 += LD_TK(lda4, lda2);
      pa1 += LD_TK(lda4, lda2);
      pb += LD_TK(ldb4, ldb2);
    }
    if (d->left && ((s + 1) % g == 0 || k0 + VME_TK >= K)) {
      cfg_mv(cfg, te);
      drain_rows(d, per, N, te);
    }
  }
}

// Software-pipelined like the _g<n> variants, with the hand-scheduled K loop
// and a readout slot every g k-steps. Inlined into each _asm_g<n> variant so g
// is a constant.
static inline __attribute__((always_inline)) void
gemm_2x1_bias_dbuf_asm(uint32_t* c, const uint8_t* at, const uint8_t* b,
                       const int32_t* bias, size_t M, size_t N, size_t K, size_t te, size_t g) {
  size_t nk = (K + VME_TK - 1) / VME_TK;
  size_t slots = (nk + g - 1) / g;
  size_t per = (2 * te + slots - 1) / slots;
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };        // nothing to read out during the first block
  size_t blk = 0;
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te, blk++) {
      if (blk & 1) block_2x1_asm(1, at, b, m0, n0, M, N, K, te, per, g, &cfg, &d);
      else         block_2x1_asm(0, at, b, m0, n0, M, N, K, te, per, g, &cfg, &d);
      cfg_mv(&cfg, te);
      drain_rows(&d, 2 * te, N, te);
      asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0) : "memory");
      drain_start(&d, c + m0 * N + n0, 2 * (blk & 1), te);
    }
  }
  cfg_mv(&cfg, te);
  drain_rows(&d, 2 * te, N, te);
  VME_VTDISCARD();
}

#define DBUF_ASM_VARIANT(g)                                                                      \
  static void vme_gemm_2x1_bias_dbuf_asm_g##g(uint32_t* c, const uint8_t* at, const uint8_t* b,  \
                                              const int32_t* bias, size_t M, size_t N, size_t K, size_t te) { \
    gemm_2x1_bias_dbuf_asm(c, at, b, bias, M, N, K, te, g);                                      \
  }
DBUF_ASM_VARIANT(1)
DBUF_ASM_VARIANT(2)
DBUF_ASM_VARIANT(4)
DBUF_ASM_VARIANT(8)

// The hand-scheduled K loop without the software pipelining (tiles 0/1, each
// block read out right after its K loop): the baseline for the _asm_g<n> variants.
static void vme_gemm_2x1_bias_asm(uint32_t* c, const uint8_t* at, const uint8_t* b,
                                  const int32_t* bias, size_t M, size_t N, size_t K, size_t te) {
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te) {
      block_2x1_asm(0, at, b, m0, n0, M, N, K, te, 0, 1, &cfg, &d);
      cfg_mv(&cfg, te);
      asm volatile("vle32.v v28, (%0)" : : "r"(bias + n0) : "memory");
      drain_start(&d, c + m0 * N + n0, 0, te);
      drain_rows(&d, 2 * te, N, te);
    }
  }
  VME_VTDISCARD();
}

// ---------------------------------------------------------------------------
// Bias folded into the matmul ("kbias"). At low K the kernels above are bound
// by the readout, whose per-row bias add (vadd.vv, waiting on its row's move)
// holds up the sf.mm queued behind it in the shared in-order issue queue.
// Here each block starts with one extra tk = 4 step that accumulates the bias
// into the tiles, so the readout is just sf.vtmv.v.t + vse32, and with v28
// free it runs as two chains (v24, v28).
//
// The bias step: A rows (1, 1, -128, -128), the same for every tile row, and
// B rows d0..d3 with bias[n] = d0 + d1 - 128 (d2 + d3), all int8, through the
// same signed sf.mm as the K loop. Four int8 products cover a 16-bit bias:
// bias must be in [-32768, 32767]. The digit rows depend only on the bias, so,
// like the weights, they're prepared once (bias_digits, in main) rather than in
// every call, and the kernels read them from bias_dig.

static int8_t bias_dig[4 * MAX_N] __attribute__((aligned(64)));   // bias digit rows: bias_dig[j*N + n]

// Splits bias[0..N) into the B rows of the bias step: with s = min(-floor(x/128), 254)
// and r = x + 128 s (both in [-256, 254]), d0 + d1 = r and d2 + d3 = s, halved.
static void bias_digits(int8_t* bd, const int32_t* bias, size_t N) {
  for (size_t n = 0, vl; n < N; n += vl) {
    vl = __riscv_vsetvl_e32m4(N - n);
    vint32m4_t x = __riscv_vle32_v_i32m4(bias + n, vl);
    vint32m4_t s = __riscv_vmin_vx_i32m4(__riscv_vneg_v_i32m4(__riscv_vsra_vx_i32m4(x, 7, vl), vl), 254, vl);
    vint32m4_t r = __riscv_vadd_vv_i32m4(x, __riscv_vsll_vx_i32m4(s, 7, vl), vl);
    vint32m4_t d0 = __riscv_vsra_vx_i32m4(r, 1, vl);
    vint32m4_t d2 = __riscv_vsra_vx_i32m4(s, 1, vl);
#define VME_STORE_DIGITS(row, v) \
    __riscv_vse8_v_i8m1(bd + (row) * N + n, __riscv_vncvt_x_x_w_i8m1(__riscv_vncvt_x_x_w_i16m2((v), vl), vl), vl)
    VME_STORE_DIGITS(0, d0);
    VME_STORE_DIGITS(1, __riscv_vsub_vv_i32m4(r, d0, vl));
    VME_STORE_DIGITS(2, d2);
    VME_STORE_DIGITS(3, __riscv_vsub_vv_i32m4(s, d2, vl));
#undef VME_STORE_DIGITS
  }
}

// The bias step's operands (under e8w4): the constant A rows in both tiles'
// A windows, and this block's columns of the digit rows as B
static inline __attribute__((always_inline)) void load_bias_step(const int8_t* bd, size_t ldb) {
  long one = 1, m128 = -128;
  asm volatile("vmv.v.x v0, %0\n\t"  "vmv.v.x v2, %0\n\t"  "vmv.v.x v4, %1\n\t"  "vmv.v.x v6, %1\n\t"
               "vmv.v.x v8, %0\n\t"  "vmv.v.x v10, %0\n\t" "vmv.v.x v12, %1\n\t" "vmv.v.x v14, %1"
               : : "r"(one), "r"(m128));
  VME_LOAD_ROW("v16", bd);
  VME_LOAD_ROW("v18", bd + ldb);
  VME_LOAD_ROW("v20", bd + 2 * ldb);
  VME_LOAD_ROW("v22", bd + 3 * ldb);
}

// drain_rows for the kbias kernels (under e32w1): up to n more rows of d's
// block, two at a time into v24 and v28, stored as they are. n even.
static inline __attribute__((always_inline)) void drain_rows2(drain_t* d, size_t n, size_t N, size_t te) {
  size_t stop = d->left > n ? d->left - n : 0;
  while (d->left > stop) {
    if (d->left == te) d->tss = d->tss_lower;
    VME_VTMV_V_T(24, d->tss);
    VME_VTMV_V_T(28, d->tss + 1);
    asm volatile("vse32.v v24, (%0)" : : "r"(d->dst) : "memory");
    asm volatile("vse32.v v28, (%0)" : : "r"(d->dst + N) : "memory");
    d->tss += 2;
    d->dst += 2 * N;
    d->left -= 2;
  }
}

// block_2x1_asm with the bias step first: the tile pair is zeroed and the bias
// step's operands loaded, then each KBIAS_ASM_STEP issues the loaded step's
// sf.mm pair (the bias step first) and loads the next full k-step, with a
// readout slot of `per` rows after every step; the last loaded step and a
// partial one (1..3 rows) take the C path. `pair` must be a constant.
static inline __attribute__((always_inline)) void
block_2x1_kbias_asm(int pair, const uint8_t* at, const uint8_t* b, const int8_t* bd,
                    size_t m0, size_t n0, size_t M, size_t N, size_t K, size_t te,
                    size_t per, int* cfg, drain_t* d) {
  const uint8_t* pa0 = at + m0;
  const uint8_t* pa1 = at + m0 + te;
  const uint8_t* pb = b + n0;
  size_t lda = M, lda2 = 2 * M, lda3 = 3 * M, lda4 = 4 * M;
  size_t ldb = N, ldb2 = 2 * N, ldb3 = 3 * N, ldb4 = 4 * N;
  size_t nst = N * sizeof(uint32_t), tkn = VME_TK, t0, t1, t2;
  cfg_mm(cfg, te, 4);  // the bias step: tk = 4
  if (pair) { VME_VTZERO(2); VME_VTZERO(3); } else { VME_VTZERO(0); VME_VTZERO(1); }
  load_bias_step(bd + n0, N);
  size_t k0 = 0;  // first row of the next step to load
  for (; k0 + VME_TK <= K; k0 += VME_TK) {
    size_t stop = d->left > per ? d->left - per : 0;
    if (pair) KBIAS_ASM_STEP("x17", "x25"); else KBIAS_ASM_STEP("x1", "x9");
  }
  *cfg = k0 ? VME_TK : 4;  // the asm steps leave tk = VME_TK; with none, the bias step's 4
  // the last loaded step: full (or the bias step, if K < VME_TK)
  if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
  if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
  if (k0 < K) {
    size_t kk = K - k0;
    load_k_2x1(pa0, pa1, pb, M, N, kk);
    if (d->left) {
      cfg_mv(cfg, te);
      drain_rows2(d, per, N, te);
    }
    cfg_mm(cfg, te, kk);
    if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
    if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
  }
  if (d->left) {
    cfg_mv(cfg, te);
    drain_rows2(d, per, N, te);
  }
}

// Software-pipelined like vme_gemm_2x1_bias_dbuf_asm_g1, with the bias folded
// into the matmul: block j's steps accumulate into one tile pair while block
// j-1 is read out of the other, `per` rows (an even count) per step
static void vme_gemm_2x1_kbias_dbuf_asm(uint32_t* c, const uint8_t* at, const uint8_t* b,
                                        const int32_t* bias, size_t M, size_t N, size_t K, size_t te) {
  (void)bias;  // the bias step reads its digit rows (bias_dig), made from bias in main
  size_t steps = (K + VME_TK - 1) / VME_TK + 1;    // the bias step, then the k-steps
  size_t per = (2 * te + steps - 1) / steps;
  per += per & 1;                    // rows go in pairs, one per chain
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };        // nothing to read out during the first block
  size_t blk = 0;
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te, blk++) {
      if (blk & 1) block_2x1_kbias_asm(1, at, b, bias_dig, m0, n0, M, N, K, te, per, &cfg, &d);
      else         block_2x1_kbias_asm(0, at, b, bias_dig, m0, n0, M, N, K, te, per, &cfg, &d);
      cfg_mv(&cfg, te);
      drain_rows2(&d, 2 * te, N, te);
      drain_start(&d, c + m0 * N + n0, 2 * (blk & 1), te);
    }
  }
  cfg_mv(&cfg, te);
  drain_rows2(&d, 2 * te, N, te);
  VME_VTDISCARD();
}

// The kbias blocks without the software pipelining (tiles 0/1, each block read
// out right after its steps): the baseline for the variant above
static void vme_gemm_2x1_kbias_asm(uint32_t* c, const uint8_t* at, const uint8_t* b,
                                   const int32_t* bias, size_t M, size_t N, size_t K, size_t te) {
  (void)bias;  // the bias step reads its digit rows (bias_dig), made from bias in main
  int cfg = CFG_NONE;
  drain_t d = { c, 0, 0, 0 };
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te) {
      block_2x1_kbias_asm(0, at, b, bias_dig, m0, n0, M, N, K, te, 0, &cfg, &d);
      cfg_mv(&cfg, te);
      drain_start(&d, c + m0 * N + n0, 0, te);
      drain_rows2(&d, 2 * te, N, te);
    }
  }
  VME_VTDISCARD();
}

// ---------------------------------------------------------------------------
// A readout slot after each sf.mm ("ilv", interleaved), with the bias in the
// matmul as in the kbias kernels. In the shared in-order issue queue, readout
// rows queued behind an sf.mm can start as soon as it does, but the next sf.mm
// waits behind the rows; a tk = 4 sf.mm lasts as long as R = VLEN/DLEN row
// readouts, so the kernels above, whose one slot per k-step follows its second
// sf.mm, keep the OPU busy only with up to R rows per k-step. Here the upper
// tile's sf.mm is followed by h rows of the drained block's upper tile and the
// lower tile's sf.mm by the same h rows of its lower tile: 2h rows per k-step,
// each slot hidden under the sf.mm ahead of it while h <= R. With h = R the
// readout keeps up from K = DLEN/2, a block's rows going out in its first
// te/h k-steps (each slot still switches e8w4 -> e32w1 -> e8w4).

// The block being read out: rows r of its upper and lower tiles go out in
// step, to C rows m0 + r and m0 + te + r
typedef struct {
  uint32_t* dstu;  // C row of the upper tile's next row
  uint32_t* dstl;  // C row of the lower tile's next row
  size_t tssu;     // their TSS
  size_t tssl;
  size_t left;     // rows per tile still to read out (0: done)
} drain2_t;

static inline void drain2_start(drain2_t* d, uint32_t* c, size_t tile, size_t te, size_t N) {
  d->dstu = c;
  d->dstl = c + te * N;
  d->tssu = vme_tss(tile, VME_TSS_ROW, 0);
  d->tssl = vme_tss(tile + 1, VME_TSS_ROW, 0);
  d->left = te;
}

// (under e32w1) n more rows of one tile, two at a time into v24 and v28 (an odd
// last one alone: the pk kernels' one-pair slots can leave an odd count)
static inline __attribute__((always_inline)) void drain_tile2(uint32_t** dst, size_t* tss, size_t n, size_t N) {
  for (size_t i = 0; i + 1 < n; i += 2) {
    VME_VTMV_V_T(24, *tss);
    VME_VTMV_V_T(28, *tss + 1);
    asm volatile("vse32.v v24, (%0)" : : "r"(*dst) : "memory");
    asm volatile("vse32.v v28, (%0)" : : "r"(*dst + N) : "memory");
    *tss += 2;
    *dst += 2 * N;
  }
  if (n & 1) {
    VME_VTMV_V_T(24, *tss);
    asm volatile("vse32.v v24, (%0)" : : "r"(*dst) : "memory");
    *tss += 1;
    *dst += N;
  }
}

static inline __attribute__((always_inline)) void drain2_rest(drain2_t* d, size_t N) {
  drain_tile2(&d->dstu, &d->tssu, d->left, N);
  drain_tile2(&d->dstl, &d->tssl, d->left, N);
  d->left = 0;
}

// A slot: e32w1, rows n of one tile two at a time (as DBUF_ASM_ROWS_PAIRS),
// back to e8w4 with tk = 4. L is the row loop's numeric label.
#define ILV_ASM_SLOT(TSS, DST, L)                                                              \
    ".insn 4, " VME_MSETMTYPEI_E32W1 "\n\t"                                                    \
    ".insn 4, " VME_MSETMTYPEI_E32W1 "\n\t"                                                    \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    "mv %[cnt], %[n]\n\t"                                                                      \
    L ": .insn r 0x57, 6, 0x21, x24, %[" TSS "], x31\n\t"         /* sf.vtmv.v.t v24 */       \
    "addi %[t3], %[" TSS "], 1\n\t"                                                            \
    "add %[t4], %[" DST "], %[nst]\n\t"                                                        \
    ".insn r 0x57, 6, 0x21, x28, %[t3], x31\n\t"                  /* sf.vtmv.v.t v28 */       \
    "vse32.v v24, (%[" DST "])\n\t"                                                            \
    "addi %[" TSS "], %[" TSS "], 2\n\t"                                                       \
    "add %[" DST "], %[t4], %[nst]\n\t"                                                        \
    "vse32.v v28, (%[t4])\n\t"                                                                 \
    "addi %[cnt], %[cnt], -2\n\t"                                                              \
    "bnez %[cnt], " L "b\n\t"                                                                  \
    ".insn 4, " VME_MSETMTYPEI_E8W4A "\n\t"                                                    \
    ".insn 4, " VME_MSETMTYPEI_E8W4A "\n\t"                                                    \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    ".insn r 0x57, 7, 0x44, x0, %[te], x1\n\t"                    /* sf.msettm te */          \
    ".insn r 0x57, 7, 0x44, x0, %[four], x2\n\t"                  /* sf.msettk 4 */

// One full k-step, entered and left under e8w4 (tm = tn = te, tk = 4) with
// its operands loaded, as KBIAS_ASM_STEP but with a slot after each sf.mm:
//  - sf.mm into the upper tile (UP: its rd encoding), the next k-step's
//    upper-tile A rows, then n rows of the drained block's upper tile;
//  - sf.mm into the lower tile (DN), the next k-step's lower-tile A rows and
//    B rows (the lower sf.mm reads this k-step's), then the same n rows of the
//    drained block's lower tile.
// Both slots, type switches included, are skipped when n == 0.
#define ILV_ASM_STEP(UP, DN)                                                                   \
  asm volatile(                                                                                \
    ".insn r 0x77, 0, 0x79, " UP ", x16, x0\n\t"                                              \
    "add %[t0], %[pa0], %[lda]\n\t"                                                            \
    OPLD("v0", "pa0")  "add %[t1], %[t0], %[lda]\n\t"                                \
    OPLD("v2", "t0")   "add %[t2], %[t1], %[lda]\n\t"                                \
    OPLD("v4", "t1")   "add %[pa0], %[t2], %[lda]\n\t"                               \
    OPLD("v6", "t2")                                                                   \
    "beqz %[n], 3f\n\t"                                                                        \
    ILV_ASM_SLOT("tssu", "dstu", "1")                                                          \
    "3: .insn r 0x77, 0, 0x79, " DN ", x16, x8\n\t"                                           \
    OPLD("v8", "pa1")  "add %[t1], %[pa1], %[lda]\n\t"                               \
    OPLD("v16", "pb")  "add %[t2], %[pb], %[ldb]\n\t"                                \
    OPLD("v10", "t1")  "add %[t1], %[t1], %[lda]\n\t"                                \
    OPLD("v18", "t2")  "add %[t2], %[t2], %[ldb]\n\t"                                \
    OPLD("v12", "t1")  "add %[t1], %[t1], %[lda]\n\t"                                \
    OPLD("v20", "t2")  "add %[t2], %[t2], %[ldb]\n\t"                                \
    OPLD("v14", "t1")  "add %[pa1], %[t1], %[lda]\n\t"                               \
    OPLD("v22", "t2")  "add %[pb], %[t2], %[ldb]\n\t"                                \
    "beqz %[n], 4f\n\t"                                                                        \
    ILV_ASM_SLOT("tssl", "dstl", "2")                                                          \
    "4:"                                                                                       \
    : [pa0] "+r"(pa0), [pa1] "+r"(pa1), [pb] "+r"(pb),                                        \
      [dstu] "+r"(d->dstu), [tssu] "+r"(d->tssu), [dstl] "+r"(d->dstl), [tssl] "+r"(d->tssl), \
      [t0] "=&r"(t0), [t1] "=&r"(t1), [t2] "=&r"(t2), [t3] "=&r"(t3), [t4] "=&r"(t4),         \
      [cnt] "=&r"(cnt)                                                                         \
    : [lda] "r"(lda), [ldb] "r"(ldb), [n] "r"(n), [te] "r"(te), [nst] "r"(nst),              \
      [four] "r"(four)                                                                         \
    : "memory")

// block_2x1_kbias_asm with ILV_ASM_STEP: n = h rows per slot until d's block
// is out (h divides te). The last loaded step and a partial one take the C
// path, slots included. `pair` must be a constant.
static inline __attribute__((always_inline)) void
block_2x1_kbias_ilv_asm(int pair, const uint8_t* at, const uint8_t* b, const int8_t* bd,
                        size_t m0, size_t n0, size_t M, size_t N, size_t K, size_t te,
                        size_t h, int* cfg, drain2_t* d) {
  const uint8_t* pa0 = at + m0;
  const uint8_t* pa1 = at + m0 + te;
  const uint8_t* pb = b + n0;
  size_t lda = M, ldb = N, nst = N * sizeof(uint32_t), four = 4, t0, t1, t2, t3, t4, cnt;
  cfg_mm(cfg, te, 4);
  if (pair) { VME_VTZERO(2); VME_VTZERO(3); } else { VME_VTZERO(0); VME_VTZERO(1); }
  load_bias_step(bd + n0, N);
  size_t k0 = 0;  // first row of the next step to load
  for (; k0 + 4 <= K; k0 += 4) {
    size_t n = d->left < h ? d->left : h;
    if (pair) ILV_ASM_STEP("x17", "x25"); else ILV_ASM_STEP("x1", "x9");
    d->left -= n;
  }
  *cfg = 4;  // the asm steps leave e8w4 with tk = 4
  // the last loaded step (full, or the bias step if K < 4)
  size_t n = d->left < h ? d->left : h;
  if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
  if (n) { cfg_mv(cfg, te); drain_tile2(&d->dstu, &d->tssu, n, N); cfg_mm(cfg, te, 4); }
  if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
  if (k0 < K) load_k_2x1(pa0, pa1, pb, M, N, K - k0);
  if (n) { cfg_mv(cfg, te); drain_tile2(&d->dstl, &d->tssl, n, N); }
  d->left -= n;
  // a partial step (1..3 rows)
  if (k0 < K) {
    size_t kk = K - k0;
    n = d->left < h ? d->left : h;
    cfg_mm(cfg, te, kk);
    if (pair) VME_MM_S_S(2, 0, 16); else VME_MM_S_S(0, 0, 16);
    if (n) { cfg_mv(cfg, te); drain_tile2(&d->dstu, &d->tssu, n, N); cfg_mm(cfg, te, kk); }
    if (pair) VME_MM_S_S(3, 8, 16); else VME_MM_S_S(1, 8, 16);
    if (n) { cfg_mv(cfg, te); drain_tile2(&d->dstl, &d->tssl, n, N); }
    d->left -= n;
  }
}

// Software-pipelined like vme_gemm_2x1_kbias_dbuf_asm, with the slots of
// ILV_ASM_STEP: h rows per tile per k-step (h = VLEN/DLEN keeps both OPU
// sequencers busy), doubled until the block's slots cover a tile. Inlined into
// each _h<n> variant so h is a constant.
static inline __attribute__((always_inline)) void
gemm_2x1_kbias_ilv_asm(uint32_t* c, const uint8_t* at, const uint8_t* b,
                       const int32_t* bias, size_t M, size_t N, size_t K, size_t te, size_t h) {
  (void)bias;  // the bias step reads its digit rows (bias_dig), made from bias in main
  size_t steps = (K + 3) / 4 + 1;    // the bias step, then the k-steps
  while (h * steps < te) h *= 2;     // stays a power of 2, so it divides te
  int cfg = CFG_NONE;
  drain2_t d = { c, c, 0, 0, 0 };    // nothing to read out during the first block
  size_t blk = 0;
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    for (size_t n0 = 0; n0 < N; n0 += te, blk++) {
      if (blk & 1) block_2x1_kbias_ilv_asm(1, at, b, bias_dig, m0, n0, M, N, K, te, h, &cfg, &d);
      else         block_2x1_kbias_ilv_asm(0, at, b, bias_dig, m0, n0, M, N, K, te, h, &cfg, &d);
      if (d.left) {  // what the slots didn't get to
        cfg_mv(&cfg, te);
        drain2_rest(&d, N);
      }
      drain2_start(&d, c + m0 * N + n0, 2 * (blk & 1), te, N);
    }
  }
  cfg_mv(&cfg, te);
  drain2_rest(&d, N);
  VME_VTDISCARD();
}

#define ILV_ASM_VARIANT(h)                                                                       \
  static void vme_gemm_2x1_kbias_ilv_asm_h##h(uint32_t* c, const uint8_t* at, const uint8_t* b,  \
                                              const int32_t* bias, size_t M, size_t N, size_t K, size_t te) { \
    gemm_2x1_kbias_ilv_asm(c, at, b, bias, M, N, K, te, h);                                      \
  }
ILV_ASM_VARIANT(2)
ILV_ASM_VARIANT(4)

// ---------------------------------------------------------------------------
// Packed operands ("pk"): the bias-in-matmul kernel with fewer instructions per
// k-step, for configs where the frontend sets the pace (VLEN/DLEN = 2: a k-step
// is only 32 OPU cycles).
//  - A^T is packed once (pack_a, in main; like the bias digits, it would be
//    prepared when a layer is loaded) so a k-step's 4 rows of both tiles of a
//    2te x te block are contiguous: one vl8re8.v loads them, the upper tile's
//    rows into the even registers of the group, the lower tile's into the odd
//    ones (the lower sf.mm's vs2 is the group's base + 1). A block's step 0,
//    the bias step, is its constant A rows (1, 1, -128, -128), packed the same
//    way, so it's a load too.
//  - Operands are double-buffered by step parity: A in v0-v7 / v8-v15, B (4
//    vle8 per step) in the even / odd registers of v16-v23. Each step loads the
//    operands of the step after next into the buffers it just consumed, so the
//    loads don't wait behind the next sf.mm.
//  - The readout goes in slots of u row pairs (row r of the drained block's
//    upper and lower tiles, into v24 / v28), fully unrolled, every g steps to
//    cover the block. The countdown to the next slot is kept in the asm, and the
//    step loop is unrolled by two (even / odd buffers), so a step without a slot
//    is its two sf.mm, its 10 loads and ~3 instructions of bookkeeping.
#define PK_STEPS_MAX ((K_DIM + 3) / 4 + 1)       // the bias step, then the k-steps
#define PK_BYTES (MAX_M * 4 * PK_STEPS_MAX)      // per m-block of 2te rows: PK_STEPS_MAX * 8te bytes
static uint8_t* apk;                             // packed A^T (pack_a); set in main

static void pack_a(uint8_t* pk, const uint8_t* at, size_t M, size_t te) {
  size_t step = 8 * te;
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {
    uint8_t* blk = pk + (m0 / (2 * te)) * PK_STEPS_MAX * step;
    for (size_t i = 0; i < 4 * te; i++) { blk[i] = 1; blk[4 * te + i] = (uint8_t)-128; }
    for (size_t st = 1; st < PK_STEPS_MAX; st++)
      for (size_t k = 0; k < 4; k++) {
        size_t row = 4 * (st - 1) + k;
        uint8_t* dst = blk + st * step + k * 2 * te;
        for (size_t j = 0, vl; j < 2 * te; j += vl) {
          vl = __riscv_vsetvl_e8m8(2 * te - j);
          __riscv_vse8_v_u8m8(dst + j, row < K_DIM ? __riscv_vle8_v_u8m8(at + row * M + m0 + j, vl)
                                                   : __riscv_vmv_v_x_u8m8(0, vl), vl);
        }
      }
  }
}

#define PK_MM(UP, DN, AU, AD, B)                                                              \
    ".insn r 0x77, 0, 0x79, " UP ", " B ", " AU "\n\t"                                       \
    ".insn r 0x77, 0, 0x79, " DN ", " B ", " AD "\n\t"
#define PK_MM0(UP, DN) PK_MM(UP, DN, "x0", "x1", "x16")   // even steps: A v0-v7, B v16, v18, ..
#define PK_MM1(UP, DN) PK_MM(UP, DN, "x8", "x9", "x17")   // odd steps:  A v8-v15, B v17, v19, ..
#define PK_LOAD(VA, VB0, VB1, VB2, VB3)                                                       \
    "add %[t0], %[pb], %[ldb]\n\t"                                                            \
    "vl8re8.v " VA ", (%[pa])\n\t"   "add %[t1], %[t0], %[ldb]\n\t"                           \
    "vle8.v " VB0 ", (%[pb])\n\t"    "add %[t2], %[t1], %[ldb]\n\t"                           \
    "vle8.v " VB1 ", (%[t0])\n\t"    "add %[pa], %[pa], %[astep]\n\t"                         \
    "vle8.v " VB2 ", (%[t1])\n\t"    "add %[pb], %[pb], %[ldb4]\n\t"                          \
    "vle8.v " VB3 ", (%[t2])\n\t"
#define PK_LD0 PK_LOAD("v0", "v16", "v18", "v20", "v22")
#define PK_LD1 PK_LOAD("v8", "v17", "v19", "v21", "v23")
#define PK_PAIR                                                                               \
    ".insn r 0x57, 6, 0x21, x24, %[tssu], x31\n\t"                /* sf.vtmv.v.t v24 */       \
    ".insn r 0x57, 6, 0x21, x28, %[tssl], x31\n\t"                /* sf.vtmv.v.t v28 */       \
    "addi %[tssu], %[tssu], 1\n\t"                                                            \
    "vse32.v v24, (%[dstu])\n\t"                                                              \
    "addi %[tssl], %[tssl], 1\n\t"                                                            \
    "vse32.v v28, (%[dstl])\n\t"                                                              \
    "add %[dstu], %[dstu], %[nst]\n\t"                                                        \
    "add %[dstl], %[dstl], %[nst]\n\t"
#define PK_PAIRS_1 PK_PAIR
#define PK_PAIRS_2 PK_PAIR PK_PAIR
#define PK_PAIRS_4 PK_PAIR PK_PAIR PK_PAIR PK_PAIR
// -DPK_MTYPE_ONCE: each slot issues its sf.msetmtypei once instead of twice. The
// RTL derives vlmul from the new SEW (VType.fromUInt), so once is enough there;
// the double issue is for the Spike behaviour vme.h describes.
#ifdef PK_MTYPE_ONCE
#define PK_MTYPE(T) ".insn 4, " T "\n\t"
#else
#define PK_MTYPE(T) ".insn 4, " T "\n\t" ".insn 4, " T "\n\t"
#endif
#define PK_SLOT(PAIRS)                                                                        \
    PK_MTYPE(VME_MSETMTYPEI_E32W1)                                                            \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    PAIRS                                                                                     \
    PK_MTYPE(VME_MSETMTYPEI_E8W4A)                                                            \
    ".insn r 0x57, 7, 0x44, x0, %[te], x0\n\t"                    /* sf.msettn te */          \
    ".insn r 0x57, 7, 0x44, x0, %[te], x1\n\t"                    /* sf.msettm te */          \
    ".insn r 0x57, 7, 0x44, x0, %[four], x2\n\t"                  /* sf.msettk 4 */
// A slot every g steps: cd counts down to it (in the asm), then u pairs if
// d's block still has rows
#define PK_SLOT_EVERY_G(U)                                                                    \
    "addi %[cd], %[cd], -1\n\t"                                                               \
    "bnez %[cd], 3f\n\t"                                                                      \
    "mv %[cd], %[g]\n\t"                                                                      \
    "beqz %[left], 3f\n\t"                                                                    \
    "addi %[left], %[left], -" #U "\n\t"                                                     \
    PK_SLOT(PK_PAIRS_##U)                                                                     \
    "3:\n\t"
#define PK_DO(BODY)                                                                           \
  asm volatile(BODY                                                                           \
    : [pa] "+r"(pa), [pb] "+r"(pb), [dstu] "+r"(d->dstu), [dstl] "+r"(d->dstl),               \
      [tssu] "+r"(d->tssu), [tssl] "+r"(d->tssl), [cd] "+r"(cd), [left] "+r"(d->left),        \
      [t0] "=&r"(t0), [t1] "=&r"(t1), [t2] "=&r"(t2)                                          \
    : [ldb] "r"(ldb), [ldb4] "r"(ldb4), [astep] "r"(astep), [te] "r"(te), [nst] "r"(nst),     \
      [four] "r"(four), [g] "r"(g)                                                            \
    : "memory")

// The block (m-block mb, columns n0) into tile pair `pair`, reading out u row
// pairs of d's block every g steps. `pair` must be a constant.
#define PK_BLOCK(U)                                                                           \
static inline __attribute__((always_inline)) void                                             \
block_pk_u##U(int pair, const uint8_t* b, size_t mb, size_t n0, size_t N, size_t K,           \
              size_t te, size_t g, int* cfg, drain2_t* d) {                                   \
  const uint8_t* pa = apk + mb * PK_STEPS_MAX * 8 * te;                                       \
  const uint8_t* pb = b + n0 + 4 * N;                       /* step 2's B rows: k = 4..7 */   \
  size_t ldb = N, ldb4 = 4 * N, astep = 8 * te, nst = N * sizeof(uint32_t), four = 4;         \
  size_t t0, t1, t2;                                                                          \
  size_t steps = (K + 3) / 4 + 1;                                                             \
  size_t cd = g;                                            /* steps to the next slot */      \
  cfg_mm(cfg, te, 4);                                                                         \
  if (pair) { VME_VTZERO(2); VME_VTZERO(3); } else { VME_VTZERO(0); VME_VTZERO(1); }          \
  /* steps 0 (the bias step) and 1 (k = 0..3) */                                              \
  asm volatile("vl8re8.v v0, (%0)" : : "r"(pa) : "memory");                                   \
  VME_LOAD_ROW("v16", bias_dig + n0);         VME_LOAD_ROW("v18", bias_dig + N + n0);         \
  VME_LOAD_ROW("v20", bias_dig + 2 * N + n0); VME_LOAD_ROW("v22", bias_dig + 3 * N + n0);     \
  asm volatile("vl8re8.v v8, (%0)" : : "r"(pa + astep) : "memory");                           \
  VME_LOAD_ROW("v17", b + n0);         VME_LOAD_ROW("v19", b + N + n0);                       \
  VME_LOAD_ROW("v21", b + 2 * N + n0); VME_LOAD_ROW("v23", b + 3 * N + n0);                   \
  pa += 2 * astep;                                                                            \
  size_t j = 0;                                                                               \
  /* pairs of steps (even, odd) that both load the step after next */                         \
  for (; j + 3 < steps; j += 2) {                                                             \
    if (pair) {                                                                               \
      PK_DO(PK_MM0("x17", "x25") PK_LD0 PK_SLOT_EVERY_G(U));                                  \
      PK_DO(PK_MM1("x17", "x25") PK_LD1 PK_SLOT_EVERY_G(U));                                  \
    } else {                                                                                  \
      PK_DO(PK_MM0("x1", "x9") PK_LD0 PK_SLOT_EVERY_G(U));                                    \
      PK_DO(PK_MM1("x1", "x9") PK_LD1 PK_SLOT_EVERY_G(U));                                    \
    }                                                                                         \
  }                                                                                           \
  /* the last 2-3 steps: loads only while there's a step after next; a partial */             \
  /* last k-step (K % 4 rows) takes its tk */                                                 \
  for (; j < steps; j++) {                                                                    \
    int pre = j + 2 < steps;                                                                  \
    if (j == steps - 1 && (K & 3)) vme_vsettk(K & 3);                                         \
    if (j & 1) {                                                                              \
      if (pre) { if (pair) PK_DO(PK_MM1("x17", "x25") PK_LD1 PK_SLOT_EVERY_G(U));             \
                 else      PK_DO(PK_MM1("x1", "x9") PK_LD1 PK_SLOT_EVERY_G(U)); }             \
      else     { if (pair) PK_DO(PK_MM1("x17", "x25") PK_SLOT_EVERY_G(U));                    \
                 else      PK_DO(PK_MM1("x1", "x9") PK_SLOT_EVERY_G(U)); }                    \
    } else {                                                                                  \
      if (pre) { if (pair) PK_DO(PK_MM0("x17", "x25") PK_LD0 PK_SLOT_EVERY_G(U));             \
                 else      PK_DO(PK_MM0("x1", "x9") PK_LD0 PK_SLOT_EVERY_G(U)); }             \
      else     { if (pair) PK_DO(PK_MM0("x17", "x25") PK_SLOT_EVERY_G(U));                    \
                 else      PK_DO(PK_MM0("x1", "x9") PK_SLOT_EVERY_G(U)); }                    \
    }                                                                                         \
  }                                                                                           \
  /* a slot leaves tk = 4; without one, a partial last step leaves its tk */                  \
  *cfg = (K & 3) ? CFG_NONE : 4;                                                              \
}                                                                                             \
static void vme_gemm_2x1_kbias_pk_u##U(uint32_t* c, const uint8_t* at, const uint8_t* b,      \
                                       const int32_t* bias, size_t M, size_t N, size_t K,     \
                                       size_t te) {                                           \
  (void)at; (void)bias;  /* A^T as packed in apk, the bias as its digit rows (main) */        \
  size_t steps = (K + 3) / 4 + 1;                                                             \
  size_t slots = te / U;                                    /* to cover a block's rows */     \
  size_t g = steps / slots ? steps / slots : 1;                                               \
  int cfg = CFG_NONE;                                                                         \
  drain2_t d = { c, c, 0, 0, 0 };                           /* nothing to read out yet */     \
  size_t blk = 0;                                                                             \
  for (size_t m0 = 0; m0 < M; m0 += 2 * te) {                                                 \
    for (size_t n0 = 0; n0 < N; n0 += te, blk++) {                                            \
      if (blk & 1) block_pk_u##U(1, b, m0 / (2 * te), n0, N, K, te, g, &cfg, &d);             \
      else         block_pk_u##U(0, b, m0 / (2 * te), n0, N, K, te, g, &cfg, &d);             \
      if (d.left) {                                         /* what the slots didn't get to */\
        cfg_mv(&cfg, te);                                                                     \
        drain2_rest(&d, N);                                                                   \
      }                                                                                       \
      drain2_start(&d, c + m0 * N + n0, 2 * (blk & 1), te, N);                                \
    }                                                                                         \
  }                                                                                           \
  cfg_mv(&cfg, te);                                                                           \
  drain2_rest(&d, N);                                                                         \
  VME_VTDISCARD();                                                                            \
}
PK_BLOCK(1)
PK_BLOCK(2)
PK_BLOCK(4)

// ---------------------------------------------------------------------------

// -DVME_TCM_BASE=<addr>: put arrays in the core's tightly coupled memory (e.g.
// 0x70000000, shuttle's WithTCM), so their accesses stay out of the L2 --
// -DVME_TCM_ARRAYS=<mask> says which: 1 A^T, 2 B, 4 C (default 3, the operands).
// They're packed from the base in that order, A^T (with the pk kernels' packed
// copy of it right after) and B at their K_DIM sizes and C at its run's M*N,
// which main checks against -DVME_TCM_SIZE (default 256 KB).
#ifdef VME_TCM_BASE
#ifndef VME_TCM_ARRAYS
#define VME_TCM_ARRAYS 3
#endif
#ifndef VME_TCM_SIZE
#define VME_TCM_SIZE (256 << 10)
#endif
#else
#define VME_TCM_ARRAYS 0
#endif
#define TCM_OFF_APK ((VME_TCM_ARRAYS & 1) ? K_DIM * MAX_M : 0)    // the packed A^T, with A^T
#define TCM_OFF_B ((VME_TCM_ARRAYS & 1) ? K_DIM * MAX_M + PK_BYTES : 0)
#define TCM_OFF_C (TCM_OFF_B + ((VME_TCM_ARRAYS & 2) ? K_DIM * MAX_N : 0))
#if VME_TCM_ARRAYS & 1
static uint8_t* const at = (uint8_t*)(VME_TCM_BASE);                       // A^T, k-major: at[k*M + m]
static uint8_t* const apk_mem = (uint8_t*)(VME_TCM_BASE) + TCM_OFF_APK;
#else
static uint8_t at[K_DIM * MAX_M] __attribute__((aligned(64)));
static uint8_t apk_mem[PK_BYTES] __attribute__((aligned(64)));
#endif
#if VME_TCM_ARRAYS & 2
static uint8_t* const bm = (uint8_t*)(VME_TCM_BASE) + TCM_OFF_B;           // B, k-major:   bm[k*N + n]
#else
static uint8_t bm[K_DIM * MAX_N] __attribute__((aligned(64)));
#endif
static int32_t c_bias[MAX_N] __attribute__((aligned(64)));       // per-output-column bias
#if VME_TCM_ARRAYS & 4
static uint32_t* const c_vme = (uint32_t*)((uint8_t*)(VME_TCM_BASE) + TCM_OFF_C);
#else
static uint32_t c_vme[MAX_M * MAX_N] __attribute__((aligned(64)));
#endif
static int32_t c_ref[MAX_M * MAX_N] __attribute__((aligned(64)));

static uint32_t lcg_state = 1;
static uint32_t lcg(void) { lcg_state = lcg_state * 1664525u + 1013904223u; return lcg_state >> 8; }

static inline size_t vme_rdcycle(void) { size_t c; asm volatile("csrr %0, mcycle" : "=r"(c)); return c; }

// The harness's whole-C passes, vectorized by hand (GCC -O2 leaves them scalar,
// and at VLEN=512's M = N = 256 they otherwise dominate RTL simulation time)
static void fill_u32(uint32_t* p, uint32_t x, size_t n) {
  for (size_t vl; n > 0; n -= vl, p += vl) {
    vl = __riscv_vsetvl_e32m8(n);
    __riscv_vse32_v_u32m8(p, __riscv_vmv_v_x_u32m8(x, vl), vl);
  }
}
static size_t count_mismatches(const uint32_t* a, const int32_t* b, size_t n) {
  size_t cnt = 0;
  for (size_t vl; n > 0; n -= vl, a += vl, b += vl) {
    vl = __riscv_vsetvl_e32m8(n);
    vbool4_t ne = __riscv_vmsne_vv_u32m8_b4(__riscv_vle32_v_u32m8(a, vl),
                                            __riscv_vle32_v_u32m8((const uint32_t*)b, vl), vl);
    cnt += __riscv_vcpop_m_b4(ne, vl);
  }
  return cnt;
}

typedef void (*gemm_fn_t)(uint32_t*, const uint8_t*, const uint8_t*, const int32_t*, size_t, size_t, size_t, size_t);

static struct {
  const char* name;
  gemm_fn_t fn;
  size_t cycles[N_SWEEP];
  size_t ndiverge[N_SWEEP];
} variants[] = {
  { "vme_gemm_2x2_bias (k4)",  vme_gemm_2x2_bias },
  { "vme_gemm_2x1_bias",       vme_gemm_2x1_bias },
  // readout slot after every sf.mm, then once every 1, 2, 4 k-steps
  { "vme_gemm_2x1_bias_dbuf_g0", vme_gemm_2x1_bias_dbuf_g0 },
  { "vme_gemm_2x1_bias_dbuf_g1", vme_gemm_2x1_bias_dbuf_g1 },
  { "vme_gemm_2x1_bias_dbuf_g2", vme_gemm_2x1_bias_dbuf_g2 },
  { "vme_gemm_2x1_bias_dbuf_g4", vme_gemm_2x1_bias_dbuf_g4 },
  // hand-scheduled K loop, without and with the software pipelining
  { "vme_gemm_2x1_bias_asm",      vme_gemm_2x1_bias_asm },
  { "vme_gemm_2x1_bias_dbuf_asm_g1", vme_gemm_2x1_bias_dbuf_asm_g1 },
  { "vme_gemm_2x1_bias_dbuf_asm_g2", vme_gemm_2x1_bias_dbuf_asm_g2 },
  { "vme_gemm_2x1_bias_dbuf_asm_g4", vme_gemm_2x1_bias_dbuf_asm_g4 },
  { "vme_gemm_2x1_bias_dbuf_asm_g8", vme_gemm_2x1_bias_dbuf_asm_g8 },
  // bias folded into the matmul, two-chain readout, without and with the pipelining
  { "vme_gemm_2x1_kbias_asm",      vme_gemm_2x1_kbias_asm },
  { "vme_gemm_2x1_kbias_dbuf_asm", vme_gemm_2x1_kbias_dbuf_asm },
  // ... with a readout slot after each sf.mm, h rows per tile per k-step
  { "vme_gemm_2x1_kbias_ilv_asm_h2", vme_gemm_2x1_kbias_ilv_asm_h2 },
  { "vme_gemm_2x1_kbias_ilv_asm_h4", vme_gemm_2x1_kbias_ilv_asm_h4 },
  // ... with A^T packed (one load per k-step), double-buffered operands, slots of u row pairs
  { "vme_gemm_2x1_kbias_pk_u1", vme_gemm_2x1_kbias_pk_u1 },
  { "vme_gemm_2x1_kbias_pk_u2", vme_gemm_2x1_kbias_pk_u2 },
  { "vme_gemm_2x1_kbias_pk_u4", vme_gemm_2x1_kbias_pk_u4 },
};
#define N_VARIANTS (sizeof(variants) / sizeof(variants[0]))

// -DVARIANT_NAMES='"name","name",...': run (and print) only these variants
#ifdef VARIANT_NAMES
static const char* const run_names[] = { VARIANT_NAMES };
static int selected(const char* name) {
  for (size_t i = 0; i < sizeof(run_names) / sizeof(run_names[0]); i++) {
    const char *a = name, *b = run_names[i];
    while (*a && *a == *b) a++, b++;
    if (*a == *b) return 1;
  }
  return 0;
}
#else
static int selected(const char* name) { (void)name; return 1; }
#endif

int main(void) {
  size_t te = vme_vsettnt_e32w1((size_t)-1);
  if (te > MAX_TE) { printf("TE %lu > MAX_TE\n", te); exit(1); }
  size_t M = M_BLOCKS * 2 * te, N = N_BLOCKS * 2 * te;
  printf("VME double-buffered fused GEMM+bias (transpose-A): TE=%lu M=%lu N=%lu, sweeping K=%lu..%lu\n",
         te, M, N, SWEEP_K(0), SWEEP_K(N_SWEEP - 1));
#if VME_TCM_ARRAYS
  printf("in TCM:%s%s%s\n", VME_TCM_ARRAYS & 1 ? " A^T" : "", VME_TCM_ARRAYS & 2 ? " B" : "", VME_TCM_ARRAYS & 4 ? " C" : "");
  if ((VME_TCM_ARRAYS & 4) && TCM_OFF_C + M * N * sizeof(uint32_t) > (size_t)VME_TCM_SIZE) {
    printf("C (%lu bytes at TCM offset %lu) doesn't fit the %lu-byte TCM\n",
           (size_t)(M * N * sizeof(uint32_t)), (size_t)TCM_OFF_C, (size_t)VME_TCM_SIZE);
    exit(1);
  }
#endif

  for (size_t i = 0; i < (size_t)K_DIM * M; i++) at[i] = (uint8_t)lcg();
  for (size_t i = 0; i < (size_t)K_DIM * N; i++) bm[i] = (uint8_t)lcg();
  for (size_t j = 0; j < N; j++) c_bias[j] = (int32_t)(lcg() & 0xffff) - 0x8000;
  bias_digits(bias_dig, c_bias, N);   // the kbias kernels' bias step operands
  apk = apk_mem;
  pack_a(apk, at, M, te);             // the pk kernels' A^T

#ifndef VERIFY
#define VERIFY 1
#endif
  // The reference is extended by the new k-rows as the sweep's K grows, rather
  // than recomputed per K, to keep RTL simulation time down.
  for (size_t i = 0; i < M; i++)
    for (size_t j = 0; j < N; j++)
      c_ref[i * N + j] = c_bias[j];
  size_t k_ref = 0;

  for (size_t s = 0; s < N_SWEEP; s++) {
    size_t K = SWEEP_K(s);
#if VERIFY
    // C[m][n] = bias[n] + sum_k At[k][m]*B[k][n], with plain RVV: a strip of
    // C's row m stays in registers while k runs (the B row's sign extension and
    // the vmacc go to separate sequencers, so they overlap)
    for (size_t i = 0; i < M; i++) {
      for (size_t j = 0, vl; j < N; j += vl) {
        vl = __riscv_vsetvl_e32m8(N - j);
        vint32m8_t acc = __riscv_vle32_v_i32m8(c_ref + i * N + j, vl);
        for (size_t k = k_ref; k < K; k++) {
          vint32m8_t bk = __riscv_vsext_vf4_i32m8(__riscv_vle8_v_i8m2((const int8_t*)bm + k * N + j, vl), vl);
          acc = __riscv_vmacc_vx_i32m8(acc, (int8_t)at[k * M + i], bk, vl);
        }
        __riscv_vse32_v_i32m8(c_ref + i * N + j, acc, vl);
      }
    }
    k_ref = K;
#endif
    for (size_t v = 0; v < N_VARIANTS; v++) {
      if (!selected(variants[v].name)) continue;
      // Run once to warm up (icache/tile state), then time a second run.
      fill_u32(c_vme, 0xdeadbeef, M * N);
#ifndef NO_WARMUP
      variants[v].fn(c_vme, at, bm, c_bias, M, N, K, te);
#endif
      size_t cycles1 = vme_rdcycle();
      variants[v].fn(c_vme, at, bm, c_bias, M, N, K, te);
      size_t cycles2 = vme_rdcycle();
#ifdef PRINT_WINDOWS
      // the timed window, for the +opu_trace summaries (vme-sweeps/*_trace_summary.py)
      printf("WINDOW %s K=%lu mcycle %lu..%lu\n", variants[v].name, K, cycles1, cycles2);
#endif

      size_t ndiverge = 0;
#if VERIFY
      // the slow printing walk only on a mismatch
      ndiverge = count_mismatches(c_vme, c_ref, M * N);
      for (size_t i = 0, shown = 0; ndiverge && i < M * N && shown < 8; i++) {
        if ((int32_t)c_vme[i] != c_ref[i]) {
          printf("DIVERGENCE %s K=%lu C[%lu][%lu]: got 0x%08x, expected 0x%08x\n",
                 variants[v].name, K, i / N, i % N, c_vme[i], (uint32_t)c_ref[i]);
          shown++;
        }
      }
#endif
      variants[v].cycles[s] = cycles2 - cycles1;
      variants[v].ndiverge[s] = ndiverge;
    }
  }

  int any_diverged = 0;
  for (size_t v = 0; v < N_VARIANTS; v++) {
    if (!selected(variants[v].name)) continue;
    int diverged = 0;
    printf("-- %s --\n", variants[v].name);
    printf("k,cycles,ndiverge\n");
    for (size_t s = 0; s < N_SWEEP; s++) {
      printf("%lu,%lu,%lu\n", SWEEP_K(s), variants[v].cycles[s], variants[v].ndiverge[s]);
      if (variants[v].ndiverge[s]) diverged = 1;
    }
    printf(diverged ? "FAILED\n" : "PASSED\n");
    any_diverged |= diverged;
  }
  return any_diverged ? 1 : 0;
}
