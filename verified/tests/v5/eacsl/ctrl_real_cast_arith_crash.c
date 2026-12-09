// DEFECT: bug_real_cast_arith_crash
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int a = 1;
  /*@ assert (real)a == 1; */
  return 0;
}
