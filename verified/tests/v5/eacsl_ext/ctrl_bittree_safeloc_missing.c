// DEFECT: bug_bittree_safeloc_missing
// ROLE: control
// ISSUE: 276
// FLAGS: -m segment
// ACSL: pass
// OBSERVED: pass
#include <stdio.h>
int main(void) {
  FILE *f = stdout;
  /*@ assert \valid(f); */
  return 0;
}
