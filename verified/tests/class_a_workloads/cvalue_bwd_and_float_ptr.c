/* Genuine C99 workload exercising:
     - Fval.contains_a_zero (via Ival.contains_zero on Float inside
       Cvalue_forward.reduce_to_nearly_valid_bit_offset under
       -absolute-valid-range 0-0x1000)
     - Cvalue_backward.backward_binop_via_core (api_backward_binop on
       congruence-contradicted comparison and float/int union arithmetic)

   Target CLI:
     frama-c -no-unicode -eva -absolute-valid-range 0-0x1000 \
       -eva-subdivide-non-linear 8 -warn-special-float none \
       cvalue_bwd_and_float_ptr.c
*/

volatile int nondet_i;
volatile double nondet_d;

int main(void) {
  int x = nondet_i;
  int y = nondet_i;
  int n = nondet_i;
  int branch_hit = 0;

  /* Forward: (x == y) is {0; 1}, a = 4*n is [0..40], 0%4, sum is [0..41].
     Backward on ((x == y) + a == 2) asks (x == y) to lie in 2 - 4*n (2%4),
     which is disjoint from {0; 1}. */
  if (n >= 0 && n <= 10) {
    int a = 4 * n;
    if (((x == y) + a) == 2) {
      branch_hit = 1;
    }
  }

  /* Float-pointer union under -absolute-valid-range 0-0x1000:
     pointer arithmetic up.p + 1 invokes Cvalue_forward.assume_pointer ->
     reduce_to_nearly_valid_bit_offset(Base.null, Float [-1.0..1.0]) ->
     Ival.contains_zero -> Fval.contains_a_zero. */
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
  unsigned char *q = up.p + 1;
  int cmp = (up.p < q);

  return branch_hit + cmp;
}
