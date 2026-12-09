// DEFECT: bug_freeable_safeloc
// ROLE: control
// ISSUE: 273
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
#include <stdio.h>
int main(void) {
  /*@ assert !\freeable(stdout); */
  return 0;
}
