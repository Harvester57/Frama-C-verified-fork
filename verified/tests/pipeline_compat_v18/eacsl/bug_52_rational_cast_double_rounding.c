// DEFECT: bug_52_rational_cast_double_rounding
// ISSUE: 52
// ROLE: bug
// ACSL: pass
// OBSERVED_STOCK: warning R to float double rounding + truncation
int main(void) {
  /* Boldo (2013) double-rounding witness: 2^24 + 3 - 2^-30 = 16777219 - 2^-30.
     Direct nearest-even binary32 is 16777218.0f; double-rounding via binary64
     gives 16777220.0f. */
  /*@ assert (float)(16777219 - 1.0 / 1073741824) == 16777218.0f; */
  return 0;
}
