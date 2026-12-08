/* Issue #194: Alarms.create_predicate (Float_to_int) translates float sum
 * in exact real arithmetic (2147483584 < 2^31) instead of rounded binary32
 * (2147483520.0f + 64.0f rounds to 2^31, UB on cast to int).
 * Native WP+RTE proves float_to_int Valid (unsound); verified WP+RTE rejects it. */
/*@ requires a == 2147483520.0f; */
int f(float a) {
  return (int)(a + 64.0f);
}
