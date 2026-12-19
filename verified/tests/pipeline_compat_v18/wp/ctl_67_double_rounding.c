/* Control #67: exact dyadic binary32 constants and casts pass on both stock
   and v18 Frama-C. */
/*@ check lemma f32_exact_ok:  (float)1.125 == 1.125;
    check lemma f32_dyadic_ok: (float)0.0625 == 0.0625; */

/*@ ensures to_float_ok: \result == 1024.0; */
float to_float_right(void) {
  long long x = 1024LL;
  return (float)x;
}
