// DEFECT: bug_float_literal_trunc
// ROLE: control
// ACSL: fail
// OBSERVED: fail
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  float f = 0.5f;
  /*@ assert f != 0.5f; */
  return 0;
}
