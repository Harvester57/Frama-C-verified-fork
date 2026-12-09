// DEFECT: bug_float_literal_trunc
// ROLE: bug
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  double p = 3.141592653589793;
  /*@ assert p != 3.141592653589793d; */
  return 0;
}
