// DEFECT: bug_float_literal_trunc
// ROLE: bug
// ACSL: pass
// OBSERVED: fail
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  float f = 0.1f;
  /*@ assert f == 0.1f; */
  return 0;
}
