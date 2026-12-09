// DEFECT: bug_initialized_empty_range
// ROLE: bug
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int x;
  /*@ assert !\initialized(&x + (1 .. 0)); */
  x = 0;
  (void)x;
  return 0;
}
