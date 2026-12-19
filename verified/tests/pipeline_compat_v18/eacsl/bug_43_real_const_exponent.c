// DEFECT: bug_43_real_const_exponent
// ISSUE: 43
// ROLE: bug
// ACSL: pass
// OBSERVED_STOCK: crash (Not_a_decimal)
#include <stdio.h>

int main(void) {
  /*@ assert 1e-5 > 0; */
  /*@ assert 1e-5 == 0.00001; */
  /*@ assert 0x1.00000000000001p0 > 1; */
  return 0;
}
