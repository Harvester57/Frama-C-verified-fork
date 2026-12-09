// DEFECT: bug_real_cast_arith_crash
// ROLE: bug
// ACSL: pass
// OBSERVED: crash
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int a = 1, b = 2;
  /*@ assert (real)a / b == 0.5; */
  return 0;
}
