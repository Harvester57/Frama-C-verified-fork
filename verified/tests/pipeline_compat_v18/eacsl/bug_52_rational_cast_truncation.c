// DEFECT: bug_52_rational_cast_truncation
// ISSUE: 52
// ROLE: bug
// ACSL: pass
// OBSERVED_STOCK: fail (__gmpq_get_d truncates toward zero instead of nearest-even)
int main(void) {
  /* 1 - 2^-55 is 3/4 of the way from 1 - 2^-53 to 1.0, so nearest-even double
     is 1.0, whereas __gmpq_get_d truncates toward zero to 1 - 2^-53. */
  /*@ assert (double)(1 - 1.0 / 36028797018963968) == 1.0; */
  return 0;
}
