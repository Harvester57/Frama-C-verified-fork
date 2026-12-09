// DEFECT: bug_initialized_empty_range
// ROLE: bug
// ACSL: pass
// OBSERVED: fail
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int *p = NULL;
  /*@ assert \initialized(p + (1 .. 0)); */
  return 0;
}
