// DEFECT: bug_freeable_safeloc
// ROLE: bug
// ISSUE: 273
// FLAGS: none
// ACSL: pass
// OBSERVED: fail
#include <stdio.h>
int main(void) {
  FILE *f = stdout;
  /*@ assert !\freeable(f); */
  return 0;
}
