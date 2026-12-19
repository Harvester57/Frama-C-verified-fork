/* Bug #65: Cmath.builtin_truncate evaluates \floor/\ceil/\truncate and
   float-to-int casts via int_of_float (Q.to_float r), proving false facts. */
/*@ check lemma floor_near_bad: \floor(0.99999999999999999999) == 1;
    check lemma ceil_near_bad:  \ceil(0.99999999999999999999) == 2;
    check lemma trunc_near_bad: \truncate(-0.99999999999999999999) == -1;
    check lemma floor_big_bad:  \floor(9007199254740993.5) == 9007199254740994;
    check lemma floor_huge_bad: \floor(1e30) == 0; */

/*@ ensures bad_ll: \result == -4223372036854775808; */
long long trunc_ll_bad(void) {
  double d = 5e18;
  return (long long)d;
}

/*@ ensures bad_ull: \result == 13835058055282163712ULL; */
unsigned long long trunc_ull_bad(void) {
  float f = 4611686018427387904.0f;
  return (unsigned long long)f;
}
