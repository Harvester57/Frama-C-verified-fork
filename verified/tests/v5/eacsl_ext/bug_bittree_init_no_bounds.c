// DEFECT: bug_bittree_init_no_bounds
// ROLE: bug
// ISSUE: 275
// FLAGS: -m bittree
// ACSL: fail
// OBSERVED: pass
#include <stdlib.h>
int main(void) {
  char *p = calloc(1, 4);
  /*@ assert \initialized(p + (0..255)); */
  return 0;
}
