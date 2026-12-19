/* Bug #67: Cfloat.qmake double-rounds Q.t through binary64 before binary32. */
/*@ check lemma dr_above_mid_bad:
      (float)1.0000000596046447753906250000000000000001 == 1.0; */

/* x = 2^60 + 2^36 + 1; nearest float is 2^60 + 2^37 = 1152921642045800448 */
/*@ ensures to_float_bad: \result == 1152921504606846976.0; */
float to_float_wrong(void) {
  long long x = 1152921573326323713LL;
  return (float)x;
}
