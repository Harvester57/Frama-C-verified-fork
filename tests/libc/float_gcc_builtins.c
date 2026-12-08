/* run.config
   MACRO: COMMON_OPTS +"-machdep gcc_x86_64" +"-eva-verbose 0" +"-warn-special-float=none" +"-kernel-warn-key annot:missing-spec=inactive"
   STDOPT: @COMMON_OPTS@ +"-cpp-extra-args=-DWIDTH=1"
   STDOPT: @COMMON_OPTS@ +"-cpp-extra-args=-DWIDTH=2"
   STDOPT: @COMMON_OPTS@ +"-cpp-extra-args=-DWIDTH=3"
   STDOPT: @COMMON_OPTS@ +"-cpp-extra-args=-DWIDTH=32"
   STDOPT: @COMMON_OPTS@ +"-cpp-extra-args=-DWIDTH=64"
*/

// Test mostly syntactic compatibility with GCC builtins (e.g. right number of
// function arguments).

/*
 * SPDX-FileCopyrightText: Free Software Foundation, Inc.
 * SPDX-FileCopyrightText: CEA (Commissariat à l'énergie atomique et aux énergies alternatives)
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 */

/*
 * Tests related to GCC float builtins (with e.g. _FloatN types).
 * Based on: gcc/testsuite/gcc.dg/torture/floatn-builtin.h
 */

#define CONCATX(X, Y) X ## Y
#define CONCAT(X, Y) CONCATX (X, Y)
#define CONCAT3(X, Y, Z) CONCAT (CONCAT (X, Y), Z)

#if WIDTH == 1
# define TYPE float
# define CST(C) CONCAT(C, f)
# define FN(F) CONCAT(F, f)
#elif WIDTH == 2
# define TYPE double
# define CST(C) C
# define FN(F) F
#elif WIDTH == 3
# define TYPE long double
# define CST(C) CONCAT(C, l)
# define FN(F) CONCAT(F, l)
#elif WIDTH == 32 || WIDTH == 64
# define TYPE CONCAT (_Float, WIDTH)
# define CST(C) CONCAT3 (C, f, WIDTH)
# define FN(F) CONCAT3 (F, f, WIDTH)
#else
# error WIDTH must be 1, 2, 3, 32 or 64!
#endif

#define TEST_TYPE CONCAT3(test_type, _t_, WIDTH)

#include <stdlib.h>

extern int test_i;
extern long int test_l;
extern long long int test_ll;
extern TYPE TEST_TYPE;
extern __typeof (FN (__builtin_inf) ()) CONCAT3(test_type1, _, WIDTH);
extern __typeof (FN (__builtin_huge_val) ()) CONCAT3(test_type2, _, WIDTH);
extern __typeof (FN (__builtin_nan) ("")) CONCAT3(test_type3, _, WIDTH);
extern __typeof (FN (__builtin_nans) ("")) CONCAT3(test_type4, _, WIDTH);
extern __typeof (FN (__builtin_fabs) (0)) CONCAT3(test_type5, _, WIDTH);
extern __typeof (FN (__builtin_copysign) (0, 0)) CONCAT3(test_type6, _, WIDTH);
extern __typeof (FN (__builtin_acosh) (0)) CONCAT3(test_type7, _, WIDTH);
extern __typeof (FN (__builtin_acos) (0)) CONCAT3(test_type8, _, WIDTH);
extern __typeof (FN (__builtin_asinh) (0)) CONCAT3(test_type9, _, WIDTH);
extern __typeof (FN (__builtin_asin) (0)) CONCAT3(test_type10, _, WIDTH);
extern __typeof (FN (__builtin_atanh) (0)) CONCAT3(test_type11, _, WIDTH);
extern __typeof (FN (__builtin_atan) (0)) CONCAT3(test_type12, _, WIDTH);
extern __typeof (FN (__builtin_cbrt) (0)) CONCAT3(test_type13, _, WIDTH);
extern __typeof (FN (__builtin_cosh) (0)) CONCAT3(test_type14, _, WIDTH);
extern __typeof (FN (__builtin_cos) (0)) CONCAT3(test_type15, _, WIDTH);
extern __typeof (FN (__builtin_erfc) (0)) CONCAT3(test_type16, _, WIDTH);
extern __typeof (FN (__builtin_erf) (0)) CONCAT3(test_type17, _, WIDTH);
extern __typeof (FN (__builtin_exp2) (0)) CONCAT3(test_type18, _, WIDTH);
extern __typeof (FN (__builtin_exp) (0)) CONCAT3(test_type19, _, WIDTH);
extern __typeof (FN (__builtin_expm1) (0)) CONCAT3(test_type20, _, WIDTH);
extern __typeof (FN (__builtin_lgamma) (0)) CONCAT3(test_type21, _, WIDTH);
extern __typeof (FN (__builtin_log10) (0)) CONCAT3(test_type22, _, WIDTH);
extern __typeof (FN (__builtin_log1p) (0)) CONCAT3(test_type23, _, WIDTH);
extern __typeof (FN (__builtin_log2) (0)) CONCAT3(test_type24, _, WIDTH);
extern __typeof (FN (__builtin_logb) (0)) CONCAT3(test_type25, _, WIDTH);
extern __typeof (FN (__builtin_log) (0)) CONCAT3(test_type26, _, WIDTH);
extern __typeof (FN (__builtin_nextafter) (0, 0)) CONCAT3(test_type27, _, WIDTH);
extern __typeof (FN (__builtin_sinh) (0)) CONCAT3(test_type28, _, WIDTH);
extern __typeof (FN (__builtin_sin) (0)) CONCAT3(test_type29, _, WIDTH);
extern __typeof (FN (__builtin_tanh) (0)) CONCAT3(test_type30, _, WIDTH);
extern __typeof (FN (__builtin_tan) (0)) CONCAT3(test_type31, _, WIDTH);
extern __typeof (FN (__builtin_tgamma) (0)) CONCAT3(test_type32, _, WIDTH);
extern __typeof (FN (__builtin_atan2) (0, 0)) CONCAT3(test_type33, _, WIDTH);
extern __typeof (FN (__builtin_fdim) (0, 0)) CONCAT3(test_type34, _, WIDTH);
extern __typeof (FN (__builtin_fmod) (0, 0)) CONCAT3(test_type35, _, WIDTH);
extern __typeof (FN (__builtin_frexp) (0, &test_i)) CONCAT3(test_type36, _, WIDTH);
extern __typeof (FN (__builtin_ldexp) (0, 0)) CONCAT3(test_type37, _, WIDTH);
extern __typeof (FN (__builtin_hypot) (0, 0)) CONCAT3(test_type38, _, WIDTH);
extern __typeof (FN (__builtin_ilogb) (0)) CONCAT3(test_type39, _, WIDTH);
extern __typeof (FN (__builtin_llrint) (0)) CONCAT3(test_typet40, _, WIDTH);
extern __typeof (FN (__builtin_llround) (0)) CONCAT3(test_type41, _, WIDTH);
extern __typeof (FN (__builtin_lrint) (0)) CONCAT3(test_type42, _, WIDTH);
extern __typeof (FN (__builtin_lround) (0)) CONCAT3(test_type43, _, WIDTH);
extern __typeof (FN (__builtin_modf) (0, &TEST_TYPE)) CONCAT3(test_type44, _, WIDTH);
extern __typeof (FN (__builtin_pow) (0, 0)) CONCAT3(test_type45, _, WIDTH);
extern __typeof (FN (__builtin_remainder) (0, 0)) CONCAT3(test_type46, _, WIDTH);
extern __typeof (FN (__builtin_remquo) (0, 0, &test_i)) CONCAT3(test_type47, _, WIDTH);
extern __typeof (FN (__builtin_scalbln) (0, 0L)) CONCAT3(test_type48, _, WIDTH);
extern __typeof (FN (__builtin_scalbn) (0, 0)) CONCAT3(test_type49, _, WIDTH);

int main() {
  TYPE inf_cst = FN (__builtin_inf) ();
  TYPE huge_val_cst = FN (__builtin_huge_val) ();
  TYPE nan_cst = FN (__builtin_nan) ("");
  TYPE nans_cst = FN (__builtin_nans) ("");
  TYPE neg0 = -CST (0.0), neg1 = -CST (1.0), one = 1.0;

  TYPE r;
  if (!__builtin_isinf (inf_cst))
    abort ();
  if (!__builtin_isinf (huge_val_cst))
    abort ();
  if (inf_cst != huge_val_cst)
    abort ();
  if (!__builtin_isnan (nan_cst))
    abort ();
  if (!__builtin_isnan (nans_cst))
    abort ();
  r = FN (__builtin_fabs) (neg1);
  if (r != CST (1.0))
    abort ();
  r = FN (__builtin_copysign) (one, neg0);
  if (r != neg1)
    abort ();
  r = FN (__builtin_copysign) (inf_cst, neg1);
  if (r != -huge_val_cst)
    abort ();
  r = FN (__builtin_copysign) (-inf_cst, one);
  if (r != huge_val_cst)
    abort ();

  TYPE t1 = FN (__builtin_acosh) (CST (1.0));
  if (t1 != CST (0.0))
    abort ();
  TYPE t2 = FN (__builtin_acos) (CST (1.0));
  if (t2 != CST (0.0))
    abort ();
  TYPE t3 = FN (__builtin_asinh) (CST (0.0));
  if (t3 != CST (0.0))
    abort ();
  TYPE t4 = FN (__builtin_asin) (CST (0.0));
  if (t4 != CST (0.0))
    abort ();
  TYPE t5 = FN (__builtin_atanh) (CST (0.0));
  if (t5 != CST (0.0))
    abort ();
  TYPE t6 = FN (__builtin_atan) (CST (0.0));
  if (t6 != CST (0.0))
    abort ();
  TYPE t7 = FN (__builtin_cbrt) (CST (27.0));
  if (t7 != CST (3.0))
    abort ();
  TYPE t8 = FN (__builtin_cosh) (CST (0.0));
  if (t8 != CST (1.0))
    abort ();
  TYPE t9 = FN (__builtin_cos) (CST (0.0));
  if (t9 != CST (1.0))
    abort ();
  TYPE t10 = FN (__builtin_erfc) (CST (0.0));
  if (t10 != CST (1.0))
    abort ();
  TYPE t11 = FN (__builtin_erf) (CST (0.0));
  if (t11 != CST (0.0))
    abort ();
  TYPE t12 = FN (__builtin_exp2) (CST (1.0));
  if (t12 != CST (2.0))
    abort ();
  TYPE t13 = FN (__builtin_exp) (CST (0.0));
  if (t13 != CST (1.0))
    abort ();
  TYPE t14 = FN (__builtin_expm1) (CST (0.0));
  if (t14 != CST (0.0))
    abort ();
  TYPE t15 = FN (__builtin_log10) (CST (1.0));
  if (t15 != CST (0.0))
    abort ();
  TYPE t16 = FN (__builtin_log1p) (CST (0.0));
  if (t16 != CST (0.0))
    abort ();
  TYPE t17 = FN (__builtin_log2) (CST (1.0));
  if (t17 != CST (0.0))
    abort ();
  TYPE t18 = FN (__builtin_logb) (CST (1.0));
  if (t18 != CST (0.0))
    abort ();
  TYPE t19 = FN (__builtin_log) (CST (1.0));
  if (t19 != CST (0.0))
    abort ();
  TYPE t20 = FN (__builtin_nextafter) (CST (0.0), CST (0.0));
  if (t20 != CST (0.0))
    abort ();
  TYPE t21 = FN (__builtin_sinh) (CST (0.0));
  if (t21 != CST (0.0))
    abort ();
  TYPE t22 = FN (__builtin_sin) (CST (0.0));
  if (t22 != CST (0.0))
    abort ();
  TYPE t23 = FN (__builtin_tanh) (CST (0.0));
  if (t23 != CST (0.0))
    abort ();
  TYPE t24 = FN (__builtin_tan) (CST (0.0));
  if (t24 != CST (0.0))
    abort ();
  TYPE t25 = FN (__builtin_atan2) (CST (0.0), CST (1.0));
  if (t25 != CST (0.0))
    abort ();
  TYPE t26 = FN (__builtin_fdim) (CST (0.0), CST (0.0));
  if (t26 != CST (0.0))
    abort ();
  TYPE t27 = FN (__builtin_fmod) (CST (0.0), CST (1.0));
  if (t27 != CST (0.0))
    abort ();
  TYPE t28 = FN (__builtin_ldexp) (CST (1.0), 1);
  if (t28 != CST (2.0))
    abort ();
  TYPE t29 = FN (__builtin_hypot) (CST (3.0), CST (4.0));
  if (t29 != CST (5.0))
    abort ();
  int t30 = FN (__builtin_ilogb) (CST (1.0));
  if (t30 != 0)
    abort ();
  long long int t31 = FN (__builtin_llround) (CST (42.25));
  if (t31 != 42)
    abort ();
  long int t32 = FN (__builtin_lround) (CST (42.25));
  if (t32 != 42)
    abort ();
  TYPE t33 = FN (__builtin_pow) (CST (1.0), CST (2.0));
  if (t33 != CST (1.0))
    abort ();
  TYPE t34 = FN (__builtin_remainder) (CST (7.0), CST (4.0));
  if (t34 != -CST (1.0))
    abort ();
  TYPE t35 = FN (__builtin_scalbln) (CST (1.0), 1L);
  if (t35 != CST (2.0))
    abort ();
  TYPE t36 = FN (__builtin_scalbn) (CST (1.0), 1);
  if (t36 != CST (2.0))
    abort ();

  return 0;
}
