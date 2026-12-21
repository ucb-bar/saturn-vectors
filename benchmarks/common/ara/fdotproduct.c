// Copyright 2022 ETH Zurich and University of Bologna.
//
// SPDX-License-Identifier: Apache-2.0
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//    http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

// Author: Matteo Perotti <mperotti@iis.ee.ethz.ch>

#include "fdotproduct.h"
#define INTRINSICS
// 64-bit dot-product: a * b
double fdotp_v64b(const double *a, const double *b, size_t avl) {
  if (avl == 0) {
    return 0.0;
  }
#ifdef INTRINSICS

  size_t vlmax = __riscv_vsetvlmax_e64m8();
  size_t red_vl = (avl < vlmax) ? avl : vlmax;
  size_t vl = __riscv_vsetvl_e64m8(avl);

  vfloat64m8_t buf_a = __riscv_vle64_v_f64m8(a, vl);
  vfloat64m8_t buf_b = __riscv_vle64_v_f64m8(b, vl);
  vfloat64m8_t acc = __riscv_vfmul_vv_f64m8(buf_a, buf_b, vl);
  vfloat64m1_t red = __riscv_vfmv_s_f_f64m1(0.0, 1);

  const double *a_ = a + vl;
  const double *b_ = b + vl;
  avl -= vl;

  // Stripmine and accumulate a partial reduced vector (tail-undisturbed)
  for (; avl > 0; avl -= vl) {
    vl = __riscv_vsetvl_e64m8(avl);
    buf_a = __riscv_vle64_v_f64m8(a_, vl);
    buf_b = __riscv_vle64_v_f64m8(b_, vl);
    acc = __riscv_vfmacc_vv_f64m8_tu(acc, buf_a, buf_b, vl);
    a_ += vl;
    b_ += vl;
  }

  // Reduce and return
  red = __riscv_vfredusum_vs_f64m8_f64m1(acc, red, red_vl);
  return __riscv_vfmv_f_s_f64m1_f64(red);

#else

  size_t orig_avl = avl;
  const double *a_ = a;
  const double *b_ = b;
  double red;
  size_t vl;

  asm volatile(
      "vsetivli zero, 1, e64, m1, ta, ma\n\t"
      "vmv.s.x v0, zero\n\t"
      "vsetvli %[vl], %[avl], e64, m8, tu, ma\n\t"
      "vle64.v v8, (%[a])\n\t"
      "vle64.v v16, (%[b])\n\t"
      "vfmul.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 3\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "beqz %[avl], 2f\n\t"
      "1:\n\t"
      "vsetvli %[vl], %[avl], e64, m8, tu, ma\n\t"
      "vle64.v v8, (%[a])\n\t"
      "vle64.v v16, (%[b])\n\t"
      "vfmacc.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 3\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "bnez %[avl], 1b\n\t"
      "2:\n\t"
      "vsetvli zero, %[orig_avl], e64, m8, ta, ma\n\t"
      "vfredusum.vs v0, v24, v0\n\t"
      "vfmv.f.s %[red], v0\n\t"
      : [a] "+&r"(a_), [b] "+&r"(b_), [avl] "+&r"(avl), [vl] "=&r"(vl),
        [red] "=f"(red)
      : [orig_avl] "r"(orig_avl)
      : "v0", "v8", "v9", "v10", "v11", "v12", "v13", "v14", "v15",
        "v16", "v17", "v18", "v19", "v20", "v21", "v22", "v23",
        "v24", "v25", "v26", "v27", "v28", "v29", "v30", "v31",
        "memory");
  return red;

#endif
}

// 32-bit dot-product: a * b
float fdotp_v32b(const float *a, const float *b, size_t avl) {
  if (avl == 0) {
    return 0.0f;
  }
#ifdef INTRINSICS

  size_t vlmax = __riscv_vsetvlmax_e32m8();
  size_t red_vl = (avl < vlmax) ? avl : vlmax;
  size_t vl = __riscv_vsetvl_e32m8(avl);

  vfloat32m8_t buf_a = __riscv_vle32_v_f32m8(a, vl);
  vfloat32m8_t buf_b = __riscv_vle32_v_f32m8(b, vl);
  vfloat32m8_t acc = __riscv_vfmul_vv_f32m8(buf_a, buf_b, vl);
  vfloat32m1_t red = __riscv_vfmv_s_f_f32m1(0.0f, 1);

  const float *a_ = a + vl;
  const float *b_ = b + vl;
  avl -= vl;

  // Stripmine and accumulate a partial reduced vector (tail-undisturbed)
  for (; avl > 0; avl -= vl) {
    vl = __riscv_vsetvl_e32m8(avl);
    buf_a = __riscv_vle32_v_f32m8(a_, vl);
    buf_b = __riscv_vle32_v_f32m8(b_, vl);
    acc = __riscv_vfmacc_vv_f32m8_tu(acc, buf_a, buf_b, vl);
    a_ += vl;
    b_ += vl;
  }

  // Reduce and return
  red = __riscv_vfredusum_vs_f32m8_f32m1(acc, red, red_vl);
  return __riscv_vfmv_f_s_f32m1_f32(red);

#else

  size_t orig_avl = avl;
  const float *a_ = a;
  const float *b_ = b;
  float red;
  size_t vl;

  asm volatile(
      "vsetivli zero, 1, e32, m1, ta, ma\n\t"
      "vmv.s.x v0, zero\n\t"
      "vsetvli %[vl], %[avl], e32, m8, tu, ma\n\t"
      "vle32.v v8, (%[a])\n\t"
      "vle32.v v16, (%[b])\n\t"
      "vfmul.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 2\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "beqz %[avl], 2f\n\t"
      "1:\n\t"
      "vsetvli %[vl], %[avl], e32, m8, tu, ma\n\t"
      "vle32.v v8, (%[a])\n\t"
      "vle32.v v16, (%[b])\n\t"
      "vfmacc.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 2\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "bnez %[avl], 1b\n\t"
      "2:\n\t"
      "vsetvli zero, %[orig_avl], e32, m8, ta, ma\n\t"
      "vfredusum.vs v0, v24, v0\n\t"
      "vfmv.f.s %[red], v0\n\t"
      : [a] "+&r"(a_), [b] "+&r"(b_), [avl] "+&r"(avl), [vl] "=&r"(vl),
        [red] "=f"(red)
      : [orig_avl] "r"(orig_avl)
      : "v0", "v8", "v9", "v10", "v11", "v12", "v13", "v14", "v15",
        "v16", "v17", "v18", "v19", "v20", "v21", "v22", "v23",
        "v24", "v25", "v26", "v27", "v28", "v29", "v30", "v31",
        "memory");
  return red;

#endif
}

// 16-bit dot-product: a * b
_Float16 fdotp_v16b(const _Float16 *a, const _Float16 *b, size_t avl) {
/* #ifdef INTRINSICS */

/*   size_t orig_avl = avl; */
/*   size_t vl = __riscv_vsetvl_e16m8(avl); */

/*   vfloat16m8_t acc, buf_a, buf_b; */
/*   vfloat16m1_t red; */

/*   _Float16 *a_ = (_Float16 *)a; */
/*   _Float16 *b_ = (_Float16 *)b; */

/*   // Clean the accumulator */
/*   red = __riscv_vfmv_s_f_f16m1(0, vl); */
/*   // Stripmine and accumulate a partial reduced vector */
/*   for (; avl > 0; avl -= vl) { */
/*     vl = __riscv_vsetvl_e16m8(avl); */
/*     // Load chunk a and b */
/*     buf_a = __riscv_vle16_v_f16m8(a_, vl); */
/*     buf_b = __riscv_vle16_v_f16m8(b_, vl); */
/*     // Multiply and accumulate */
/*     if (avl == orig_avl) { */
/*       acc = __riscv_vfmul_vv_f16m8(buf_a, buf_b, vl); */
/*     } else { */
/*       acc = __riscv_vfmacc_vv_f16m8(acc, buf_a, buf_b, vl); */
/*     } */
/*     // Bump pointers */
/*     a_ += vl; */
/*     b_ += vl; */
/*   } */

/*   // Reduce and store */
/*   red = __riscv_vfredusum_vs_f16m8_f16m1(red, acc, red, vl); */
/*   return __riscv_vfmv_f_s_f16m1_f16(red); */

/* #else */

  if (avl == 0) {
    return (_Float16)0;
  }

  size_t orig_avl = avl;
  const _Float16 *a_ = a;
  const _Float16 *b_ = b;
  _Float16 red;
  size_t vl;

  asm volatile(
      "vsetivli zero, 1, e16, m1, ta, ma\n\t"
      "vmv.s.x v0, zero\n\t"
      "vsetvli %[vl], %[avl], e16, m8, tu, ma\n\t"
      "vle16.v v8, (%[a])\n\t"
      "vle16.v v16, (%[b])\n\t"
      "vfmul.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 1\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "beqz %[avl], 2f\n\t"
      "1:\n\t"
      "vsetvli %[vl], %[avl], e16, m8, tu, ma\n\t"
      "vle16.v v8, (%[a])\n\t"
      "vle16.v v16, (%[b])\n\t"
      "vfmacc.vv v24, v8, v16\n\t"
      "sub %[avl], %[avl], %[vl]\n\t"
      "slli %[vl], %[vl], 1\n\t"
      "add %[a], %[a], %[vl]\n\t"
      "add %[b], %[b], %[vl]\n\t"
      "bnez %[avl], 1b\n\t"
      "2:\n\t"
      "vsetvli zero, %[orig_avl], e16, m8, ta, ma\n\t"
      "vfredusum.vs v0, v24, v0\n\t"
      "vfmv.f.s %[red], v0\n\t"
      : [a] "+&r"(a_), [b] "+&r"(b_), [avl] "+&r"(avl), [vl] "=&r"(vl),
        [red] "=f"(red)
      : [orig_avl] "r"(orig_avl)
      : "v0", "v8", "v9", "v10", "v11", "v12", "v13", "v14", "v15",
        "v16", "v17", "v18", "v19", "v20", "v21", "v22", "v23",
        "v24", "v25", "v26", "v27", "v28", "v29", "v30", "v31",
        "memory");
  return red;

/* #endif */
}

double fdotp_s64b(const double *a, const double *b, size_t avl) {
  double acc0, acc1, acc2, acc3, acc4, acc5, acc6, acc7;

  acc0 = 0;
  acc1 = 0;
  acc2 = 0;
  acc3 = 0;
  acc4 = 0;
  acc5 = 0;
  acc6 = 0;
  acc7 = 0;

  for (uint64_t i = 0; i < avl; i += 8) {
    acc0 += a[i + 0] * b[i + 0];
    acc1 += a[i + 1] * b[i + 1];
    acc2 += a[i + 2] * b[i + 2];
    acc3 += a[i + 3] * b[i + 3];
    acc4 += a[i + 4] * b[i + 4];
    acc5 += a[i + 5] * b[i + 5];
    acc6 += a[i + 6] * b[i + 6];
    acc7 += a[i + 7] * b[i + 7];
  }

  acc0 += acc1;
  acc2 += acc3;
  acc4 += acc5;
  acc6 += acc7;

  acc0 += acc2;
  acc4 += acc6;

  acc0 += acc4;

  return acc0;
}

float fdotp_s32b(const float *a, const float *b, size_t avl) {
  float acc0, acc1, acc2, acc3, acc4, acc5, acc6, acc7;

  acc0 = 0;
  acc1 = 0;
  acc2 = 0;
  acc3 = 0;
  acc4 = 0;
  acc5 = 0;
  acc6 = 0;
  acc7 = 0;

  for (uint64_t i = 0; i < avl; i += 8) {
    acc0 += a[i + 0] * b[i + 0];
    acc1 += a[i + 1] * b[i + 1];
    acc2 += a[i + 2] * b[i + 2];
    acc3 += a[i + 3] * b[i + 3];
    acc4 += a[i + 4] * b[i + 4];
    acc5 += a[i + 5] * b[i + 5];
    acc6 += a[i + 6] * b[i + 6];
    acc7 += a[i + 7] * b[i + 7];
  }

  acc0 += acc1;
  acc2 += acc3;
  acc4 += acc5;
  acc6 += acc7;

  acc0 += acc2;
  acc4 += acc6;

  acc0 += acc4;

  return acc0;
}

_Float16 fdotp_s16b(const _Float16 *a, const _Float16 *b, size_t avl) {
  _Float16 acc0, acc1, acc2, acc3, acc4, acc5, acc6, acc7;

  acc0 = 0;
  acc1 = 0;
  acc2 = 0;
  acc3 = 0;
  acc4 = 0;
  acc5 = 0;
  acc6 = 0;
  acc7 = 0;

  for (uint64_t i = 0; i < avl; i += 8) {
    acc0 += a[i + 0] * b[i + 0];
    acc1 += a[i + 1] * b[i + 1];
    acc2 += a[i + 2] * b[i + 2];
    acc3 += a[i + 3] * b[i + 3];
    acc4 += a[i + 4] * b[i + 4];
    acc5 += a[i + 5] * b[i + 5];
    acc6 += a[i + 6] * b[i + 6];
    acc7 += a[i + 7] * b[i + 7];
  }

  acc0 += acc1;
  acc2 += acc3;
  acc4 += acc5;
  acc6 += acc7;

  acc0 += acc2;
  acc4 += acc6;

  acc0 += acc4;

  return acc0;
}
