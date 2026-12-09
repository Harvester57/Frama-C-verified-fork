// DEFECT: bug_patricia_lookup_uninit
// ROLE: bug
// ISSUE: 274
// FLAGS: -m bittree -e -O2
// ACSL: pass
// OBSERVED: fail
#include <stdlib.h>
int main(void) {
  int *p = malloc(sizeof(int));
  /*@ assert \freeable(p); */
  free(p);
  return 0;
}
