/* Control #65: small exact \floor/\ceil/\truncate and float-to-int casts
   that pass on both stock and v18 Frama-C. */
/*@ check lemma floor_small_ok: \floor(1.5) == 1;
    check lemma ceil_small_ok:  \ceil(1.5) == 2;
    check lemma trunc_small_ok: \truncate(-1.5) == -1;
    check lemma floor_int_ok:   \floor(42.0) == 42;
    check lemma cast_int_ok:    (integer)3.75 == 3; */

/*@ ensures ok_ll: \result == 42; */
long long trunc_ll_ok(void) {
  double d = 42.5;
  return (long long)d;
}

/*@ ensures ok_ull: \result == 100ULL; */
unsigned long long trunc_ull_ok(void) {
  float f = 100.25f;
  return (unsigned long long)f;
}
