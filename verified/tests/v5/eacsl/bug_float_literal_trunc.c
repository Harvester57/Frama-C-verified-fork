// DEFECT: bug_float_literal_trunc
// ROLE: bug
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  float f = 0.1f;
  /*@ assert f != 0.1f; */
  return 0;
}
