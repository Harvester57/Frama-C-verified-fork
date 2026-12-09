// DEFECT: bug_bittree_safeloc_missing
// ROLE: bug
// ISSUE: 276
// FLAGS: -m bittree
// ACSL: pass
// OBSERVED: fail
#include <stdio.h>
int main(void) {
  FILE *f = stdout;
  /*@ assert \valid(f); */
  return 0;
}
