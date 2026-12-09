// DEFECT: bug_initialized_empty_range
// ROLE: control
// ACSL: fail
// OBSERVED: fail
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int t[4];
  /*@ assert !\initialized(&t[0] + (2 .. 1)); */
  t[0] = 0;
  (void)t;
  return 0;
}
