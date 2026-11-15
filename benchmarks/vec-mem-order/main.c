// vec-mem-order: vector loads and stores to overlapping addresses, issued back
// to back so both are in flight together, checked against a scalar shadow copy:
//   store then load (the load sees the new data where they overlap),
//   load then store (the load still sees the old data),
//   store then store (the younger store's data wins), also strided.
// Run in DRAM and, with -DTCM_BASE=<addr> (e.g. 0x70000000 on shuttle's WithTCM),
// in the core's TCM. These orderings are the vector unit's to keep (its load and
// store queues hold overlapping younger accesses back), and must not depend on
// loads and stores sharing one memory port: saturn's tlSplitPorts gives them
// separate TileLink edges.
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <riscv_vector.h>

#define N 4096          // words per test region
#define TRIALS 300

static uint32_t dram[N] __attribute__((aligned(64)));
static uint32_t shadow[N];
static uint32_t a[N], got[N], prev_a[N], old[N];

static uint32_t seed = 1;
static uint32_t rnd(void) { seed = seed * 1664525u + 1013904223u; return seed >> 4; }

static size_t fails, checks, first_bad;

// 1 (and the first mismatch in first_bad) if g differs from want
static int compare(const char* what, const char* where, size_t trial, const uint32_t* g, const uint32_t* want, size_t n) {
  checks++;
  for (size_t i = 0; i < n; i++) {
    if (g[i] != want[i]) {
      if (fails < 20)
        printf("FAIL %s (%s) trial %lu [%lu of %lu]: got 0x%08x, expected 0x%08x\n", what, where, trial, i, n, g[i], want[i]);
      fails++;
      first_bad = i;
      return 1;
    }
  }
  return 0;
}

// dst[0..n) = src[0..n), as unit-stride vector loads and stores
static inline void vcopy(uint32_t* dst, const uint32_t* src, size_t n) {
  for (size_t vl; n > 0; n -= vl, src += vl, dst += vl) {
    vl = __riscv_vsetvl_e32m4(n);
    __riscv_vse32_v_u32m4(dst, __riscv_vle32_v_u32m4(src, vl), vl);
  }
}

// dst[i * stride] = src[i] for i < n, as strided vector stores
static inline void vscatter_strided(uint32_t* dst, size_t stride, const uint32_t* src, size_t n) {
  for (size_t vl; n > 0; n -= vl, src += vl, dst += vl * stride) {
    vl = __riscv_vsetvl_e32m4(n);
    __riscv_vsse32_v_u32m4(dst, stride * sizeof(uint32_t), __riscv_vle32_v_u32m4(src, vl), vl);
  }
}

static void run(uint32_t* r, const char* where) {
  size_t vlmax = __riscv_vsetvlmax_e32m4();
  for (size_t i = 0; i < N; i++) shadow[i] = r[i] = rnd();
  for (size_t t = 0; t < TRIALS; t++) {
    size_t kind = rnd() % 4;
    size_t len = 1 + rnd() % (4 * vlmax);              // 1..4 vector ops
    size_t len2 = 1 + rnd() % (4 * vlmax);
    size_t off = rnd() % (N - 2 * len);
    // the second access starts anywhere from len2 - 1 words before the first to its last word
    long o2 = (long)off + (long)(rnd() % (len + len2 - 1)) - (long)(len2 - 1);
    size_t off2 = o2 < 0 ? 0 : (size_t)o2 > N - len2 ? N - len2 : (size_t)o2;
    for (size_t i = 0; i < len; i++) prev_a[i] = a[i];
    for (size_t i = 0; i < len; i++) a[i] = rnd();
    switch (kind) {
    case 0:  // store, then an overlapping load
      vcopy(r + off, a, len);
      vcopy(got, r + off2, len2);
      for (size_t i = 0; i < len2; i++) old[i] = shadow[off2 + i];
      for (size_t i = 0; i < len; i++) shadow[off + i] = a[i];
      if (compare("store->load", where, t, got, shadow + off2, len2)) {
        // what the failing word held: before the store, or this word's previous source
        size_t i = first_bad;
        long s = (long)(off2 + i) - (long)off;
        printf("  off=%lu len=%lu off2=%lu len2=%lu: word %lu held 0x%08x before the store%s",
               off, len, off2, len2, off2 + i, old[i], s >= 0 && (size_t)s < len ? "" : "\n");
        if (s >= 0 && (size_t)s < len) printf("; its source a[%ld] was 0x%08x the trial before\n", s, prev_a[s]);
      }
      break;
    case 1:  // load, then an overlapping store
      vcopy(got, r + off2, len2);
      vcopy(r + off, a, len);
      compare("load->store", where, t, got, shadow + off2, len2);
      for (size_t i = 0; i < len; i++) shadow[off + i] = a[i];
      break;
    case 2:  // store, then an overlapping store, then read back
      vcopy(r + off, a, len);
      vcopy(r + off2, a + len / 2, len2 < len - len / 2 ? len2 : len - len / 2);
      for (size_t i = 0; i < len; i++) shadow[off + i] = a[i];
      for (size_t i = 0; i < len2 && i < len - len / 2; i++) shadow[off2 + i] = a[len / 2 + i];
      vcopy(got, r + off, 2 * len < N - off ? 2 * len : N - off);
      compare("store->store", where, t, got, shadow + off, 2 * len < N - off ? 2 * len : N - off);
      break;
    default: {  // strided store, then a unit-stride load over its span
      size_t stride = 2 + rnd() % 3, n = 1 + len / stride;
      vscatter_strided(r + off, stride, a, n);
      vcopy(got, r + off, (n - 1) * stride + 1);
      for (size_t i = 0; i < n; i++) shadow[off + i * stride] = a[i];
      compare("strided store->load", where, t, got, shadow + off, (n - 1) * stride + 1);
    }
    }
  }
  compare("final contents", where, TRIALS, r, shadow, N);
}

int main(void) {
  printf("vec-mem-order: VLEN=%lu bits, %d trials per region\n", __riscv_vsetvlmax_e8m1() * 8, TRIALS);
  run(dram, "DRAM");
#ifdef TCM_BASE
  run((uint32_t*)(TCM_BASE), "TCM");
#endif
  printf("%lu checks, %lu failed\n", checks, fails);
  printf(fails ? "FAILED\n" : "PASSED\n");
  return fails ? 1 : 0;
}
