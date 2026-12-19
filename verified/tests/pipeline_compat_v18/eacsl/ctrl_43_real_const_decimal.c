// DEFECT: bug_43_real_const_exponent
// ISSUE: 43
// ROLE: control
// ACSL: pass
// OBSERVED_STOCK: pass
int main(void) {
  /*@ assert 1 + 0.1 == 2 - 0.9; */
  return 0;
}
