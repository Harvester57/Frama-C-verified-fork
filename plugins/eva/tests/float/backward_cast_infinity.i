/* run.config*
   OPT: -eva @EVA_OPTIONS@ -warn-special-float none
   OPT: -eva @EVA_OPTIONS@ -warn-special-float nan
*/

/* Regression tests for backward_cast preserving -inf and +inf when casting
   from a more precise floating-point format to a less precise one,
   typically from double to float. */

volatile double any_double;
volatile long double any_long_double;
const float INFINITY = 1. / 0.;

void test_backward_cast_double_to_float(void) {
  double d = any_double;
  if ((float)d <= -1.0f) {
    // Must contains all doubles below -1, including neg infinity.
    Frama_C_show_each_le_minus_one(d);
  }
  if ((float)d >= 1.0f) {
    // Must contains all doubles above 1, including pos infinity.
    Frama_C_show_each_ge_one(d);
  }

  if ((float)d == -INFINITY) {
    // Must contains -INF and all finite doubles that overflow to float -INF.
    Frama_C_show_each_eq_neg_inf(d);
  }
  if ((float)d == INFINITY) {
    // Must contains INF and all finite doubles that overflow to float INF.
    Frama_C_show_each_eq_pos_inf(d);
  }

  d = -INFINITY;
  if ((float)d == -INFINITY) {
    Frama_C_show_each_neg_infinity(d); // Must still contains -INFINITY
  }
  d = INFINITY;
  if ((float)d == INFINITY) {
    Frama_C_show_each_pos_infinity(d); // Must still contains +INFINITY
  }
}

void test_long_double_cast(void) {
  long double ld = any_long_double;
  if ((float)ld <= -1.0f) {
    Frama_C_show_each_le_minus_one(ld);
  }
  if ((double)ld >= 1.0) {
    Frama_C_show_each_ge_one(ld);
  }
}

void main(void) {
  test_backward_cast_double_to_float();
  test_long_double_cast();
}
