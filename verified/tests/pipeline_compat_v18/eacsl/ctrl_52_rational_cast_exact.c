// DEFECT: bug_52_rational_cast_double_rounding
// ISSUE: 52
// ROLE: control
// ACSL: pass
// OBSERVED_STOCK: pass
int main(void) {
  /*@ assert (double)(1.0 / 2.0) == 0.5; */
  /*@ assert (float)(3.0 / 4.0) == 0.75f; */
  return 0;
}
