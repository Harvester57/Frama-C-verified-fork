/* Genuine C99 + ACSL workload exercising all E-ACSL v20 verified operations
   (Eacsl_core_rocq 58 ops + Eacsl_ext_core_rocq 41 ops):
     - integer/interval arithmetic, shifts, unary negation, casts, \sum/\numof
     - float/real literals, comparisons, conditional narrowing, GMP arithmetic
     - quantifiers (\forall, \exists, nested \at, empty guard), \at predicates
     - function contracts (behaviors, assumes, requires, ensures, complete/disjoint)
     - logic functions and inductive predicates
     - memory predicates (\valid, \valid_read, \initialized, \freeable,
       \object_pointer, \separated, \block_length, \offset, \base_addr,
       read-only const global, array equality, stdio safe locations)
     - libc builtins (memcpy, memcmp, strncat, sprintf, snprintf), helper calls,
       switch/continue monitored locals, function pointer calls, malloc/free,
       one-past-end pointers, and C99 VLAs
     - Interlang constant folding and GMP-only instrumentation modes

   Target CLI:
     (1) frama-c -no-unicode -e-acsl -e-acsl-temporal-validity -machdep x86_64 \
           eacsl_v20_full_coverage.c
     (2) frama-c -no-unicode -e-acsl -e-acsl-O-gmp-only -machdep x86_64 \
           eacsl_v20_full_coverage.c
     (3) frama-c -no-unicode -e-acsl -e-acsl-interlang -machdep x86_64 \
           eacsl_v20_full_coverage.c
*/

#include <limits.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

const int g_const_scalar = 42;
int g_arr[8] = {1, 2, 3, 4, 5, 6, 7, 8};

/*@
  logic integer add_one(integer x) = x + 1;
  logic integer count_pos(integer n) = \numof(0, n, \lambda integer i; i >= 0);
  logic integer sum_upto(integer n) = \sum(0, n, \lambda integer i; i);
  inductive even(integer n) {
    case even_zero: even(0);
    case even_step: \forall integer n; n >= 0 ==> even(n) ==> even(n + 2);
  }
*/

/*@
  requires x >= -100 && x <= 100;
  behavior pos:
    assumes x > 0;
    requires x <= 100;
    ensures \result >= 1;
  behavior nonpos:
    assumes x <= 0;
    requires x >= -100;
    ensures \result <= 0;
  complete behaviors pos, nonpos;
  disjoint behaviors pos, nonpos;
*/
static int test_contract(int x) {
  int y = x;
  /*@ assert \at(x, Pre) == y; */
  /*@ assert \at(x > 0, Pre) ==> y > 0; */
  /*@ assert add_one(x) == x + 1; */
  /*@ assert count_pos(3) == 4; */
  /*@ assert sum_upto(3) == 6; */
  /*@ assert \sum(0, 0, \lambda integer i; -2147483647) == -2147483647; */
  /*@ assert \sum(1, 0, \lambda integer i; 3000000000) == 0; */
  /*@ assert even(4); */
  return y;
}

static void test_arith_and_float(
    int a, int b, unsigned int u, short s, unsigned short us, signed char sc,
    unsigned long long ull, float fl) {
  /*@ assert (a + b) - (a - b) == 2 * b; */
  /*@ assert (s + 2147450880) <= 2147483647; */
  /*@ assert (a * 3) / 1 == a * 3; */
  /*@ assert (us * 65537) <= 4294967295; */
  /*@ assert (a % 7) >= -6; */
  /*@ assert (u % (a > 0 ? -2147483649 : -1)) >= 0; */
  /*@ assert (1 << 3) == 8; */
  /*@ assert (us << 1) >= 0; */
  /*@ assert (u << 0) == u; */
  /*@ assert (16 >> 2) == 4; */
  /*@ assert -a == 0 - a; */
  /*@ assert (int)((unsigned char)65) == 65; */
  /*@ assert (unsigned char)300 == 44; */
  /*@ assert ((unsigned int)(0 - 1)) >= u; */
  /*@ assert ((unsigned long)(0 - 1)) >= ull; */
  /*@ assert ((int)(2147483646 + 1)) >= a; */
  /*@ assert ((0 - 5) == -5) && (a == a); */
  /*@ assert (-(2 + 3) == -5) && (a == a); */
  /*@ assert (1 + 2 == 3) && (5 - 2 == 3) && (2 * 3 == 6) && (6 / 2 == 3) && (7 % 3 == 1); */
  /*@ assert !(0 == 1) && (!(1 == 1) || (a == a)) && (1 < 2) && (2 > 1) && (2 <= 2) && (2 >= 2) && (1 != 2); */
  /*@ assert (1 ? 10 : 20) == 10; */
  /*@ assert 0.1 + 0.2 > 0.0; */
  /*@ assert 0.1234567890123456 == 0.1234567890123456; */
  /*@ assert 0x1.0000000000001p0 == 0x1.0000000000001p0; */
  /*@ assert (double)1.5 == 1.5; */
  /*@ assert (float)1.25f == 1.25f; */
  /*@ assert (a == 1.5 ? a : 0) >= 0; */
  /*@ assert (fl == 1.25) ==> (fl > 0.0); */
  /*@ assert (a == 1.5) ==> (a == 1); */
  /*@ assert ((int)1.5) == 1; */
  /*@ assert (fl == (float)a) ==> (fl == (float)a); */
  /*@ assert ull + 1 > ull; */
  /*@ assert \forall integer i; 0 <= i < 4 ==> i >= 0; */
  /*@ assert \exists integer j; 0 <= j < 4 && j == 2; */
  /*@ assert \forall integer i, j; 0 <= i < 2 && 0 <= j < 2 ==> \at(i + j, Here) >= 0; */
  /*@ assert \forall integer k; 5 <= k < 2 ==> k == 0; */
  (void)a;
  (void)b;
  (void)u;
  (void)s;
  (void)us;
  (void)sc;
  (void)ull;
  (void)fl;
}

static int helper_ret(int x) {
  return x + 1;
}

static int *fp_target(int *p) {
  return p;
}

static int test_memory_and_libc(int vla_len) {
  int local_a[4] = {1, 2, 3, 4};
  int local_b[4] = {1, 2, 3, 4};
  int dst[4];
  char buf[32] = "hi";
  char sbuf[32];

  /*@ assert \valid(&local_a[0..3]); */
  /*@ assert \valid_read(&g_const_scalar); */
  /*@ assert \initialized(&local_a[0]); */
  /*@ assert \object_pointer(&local_a[0]); */
  /*@ assert \separated(&local_a[0], &local_b[0]); */
  /*@ assert \block_length(&local_a[0]) == sizeof(local_a); */
  /*@ assert \offset(&local_a[0]) == 0; */
  /*@ assert \base_addr(&local_a[0]) == (void *)&local_a[0]; */
  /*@ assert \valid(stdout); */
  /*@ assert \valid_read(stdin); */
  /*@ assert \initialized(stdout); */
  /*@ assert !\freeable(stdout); */
  /*@ assert \object_pointer(stdout); */
  /*@ assert local_a == local_b; */

  memcpy(dst, local_a, sizeof(local_a));
  int cmp = memcmp(dst, local_a, sizeof(local_a));
  strncat(buf, "xy", 2);
  sprintf(sbuf, "%d", 123);
  snprintf(sbuf, sizeof(sbuf), "%d", 456);

  int sum = cmp;
  for (int i = 0; i < 4; i++) {
    switch (i) {
      case 1: {
        int sw_loc = i;
        /*@ assert \valid(&sw_loc); */
        if (sw_loc == 1) continue;
        break;
      }
      default:
        sum += helper_ret(i);
        break;
    }
  }

  /* C99 VLA + temporal one-past-end + function pointer + heap reuse */
  int n = (vla_len > 0 && vla_len <= 4) ? vla_len : 2;
  int vla[n];
  vla[0] = sum;
  /*@ assert \valid(&vla[0]); */

  int *p = &local_a[0];
  int *end_p = &local_a[4];
  /*@ assert \object_pointer(end_p); */
  int *(*fn)(int *) = &fp_target;
  int *q = fn(p);
  int *m = (int *)malloc(sizeof(int));
  if (m) {
    /*@ assert \freeable(m); */
    *m = vla[0] + *q;
    sum += *m;
    free(m);
  }
  return sum + (int)(end_p - p);
}

int main(void) {
  int r = test_contract(5);
  test_arith_and_float(r, 3, 100U, 10, 20U, 5, 100ULL, 1.25f);
  int total = test_memory_and_libc(3);
  return total + g_arr[0];
}
