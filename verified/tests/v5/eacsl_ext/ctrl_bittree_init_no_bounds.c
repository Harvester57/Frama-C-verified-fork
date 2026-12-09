// DEFECT: bug_bittree_init_no_bounds
// ROLE: control
// ISSUE: 275
// FLAGS: -m segment
// ACSL: fail
// OBSERVED: fail
#include <stdlib.h>
int main(void) {
  char *p = calloc(1, 4);
  /*@ assert \initialized(p + (0..255)); */
  return 0;
}
