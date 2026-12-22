/* Genuine C99 bit-manipulation, signed right-shift, union type-punning,
   memexec bitwise global overwrite, and float-pointer workload exercising:
     - native bitwise/offsm sign-bit propagation (ov_sign_bit, ov_signed_default)
     - offsm_domain reuse/overwrite -> Lmap_bitwise.add_base (api_lmb_top_bot_add_base)
     - verified_bitwise.hash (bw_hash_offsm_or_top) under native equality domain
     - cvalue backward_binop_via_core (api_backward_binop)

   Target CLI:
     frama-c -no-unicode -eva -eva-domains cvalue,bitwise \
       -absolute-valid-range 0-0x1000 -eva-subdivide-non-linear 4 \
       -warn-special-float none bitwise_signed_shift_and_cvalue_bwd.c
     frama-c -no-unicode -eva -eva-domains cvalue,equality,verified-bitwise \
       -warn-special-float none bitwise_signed_shift_and_cvalue_bwd.c
*/

#include <stdint.h>

volatile int nondet_i;
volatile float nondet_f;
volatile double nondet_d;

unsigned int g_bw_packed;

struct bw_halves {
  unsigned short lo;
  unsigned short hi;
};

struct partial_word {
  signed char lo;
  signed char hi;
};

static int offsm_write_global(int a, int b) {
  union {
    struct bw_halves h;
    unsigned int u;
  } tmp;
  tmp.h.lo = (unsigned short)(a & 0xffff);
  tmp.h.hi = (unsigned short)(b & 0xffff);
  /* Multi-interval offsetmap (2 distinct 16-bit intervals) forces offsm_domain
     to retain g_bw_packed so memexec reuse exercises Lmap_bitwise.add_base. */
  g_bw_packed = tmp.u;
  return (int)((tmp.u >> 1) & 0x7fffffffU);
}

int main(void) {
  /* Signed right shifts under native bitwise (offsm) domain */
  int s1 = nondet_i ? -16 : -4;
  int s2 = nondet_i ? -128 : 64;
  int r1 = s1 >> 2;
  int r2 = s2 >> 3;

  struct partial_word pw;
  pw.lo = -8;
  pw.hi = nondet_i ? -1 : 1;
  int combined = ((int)pw.hi << 8) | ((int)pw.lo & 0xff);
  int r3 = combined >> 4;

  /* Repeated call writing global triggers offsm_domain.reuse -> Memory.add_base */
  int h1 = offsm_write_global(s1, s2);
  int h2 = offsm_write_global(s1, s2);
  int eq_copy = h1;
  if (eq_copy == h2) {
    r1 += 1;
  }

  /* Disjoint-from-{0;1} comparison backward evaluation (api_backward_binop) */
  int x = nondet_i;
  int y = nondet_i;
  int k = nondet_i ? 2 : 3;
  int cmp_branch = 0;
  if ((x == y) == k) {
    cmp_branch = 1;
  }

  /* Float/int union type-punning backward arithmetic */
  union {
    float f;
    int i;
  } u;
  float fv = nondet_f;
  if (fv >= -2.0f && fv <= 2.0f) {
    u.f = fv;
  } else {
    u.f = 0.0f;
  }
  int pun_branch = 0;
  if ((u.i + 1) == 5) {
    pun_branch = 1;
  }
  if ((u.i - 1) == 3) {
    pun_branch += 2;
  }

  /* Null-base float-pointer union under -absolute-valid-range */
  union {
    double d;
    unsigned char *p;
  } up;
  double dv = nondet_d;
  if (dv >= -1.0 && dv <= 1.0) {
    up.d = dv;
  } else {
    up.d = 0.0;
  }
  int null_read = 0;
  if (up.p != 0) {
    null_read = (int)(*up.p);
  }

  return r1 + r2 + r3 + h1 + h2 + (int)g_bw_packed + cmp_branch + pun_branch + null_read;
}
