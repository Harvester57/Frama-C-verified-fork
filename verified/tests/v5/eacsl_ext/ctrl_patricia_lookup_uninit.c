// DEFECT: bug_patricia_lookup_uninit
// ROLE: control
// ISSUE: 274
// FLAGS: -m segment -e -O2
// ACSL: pass
// OBSERVED: pass
#include <stdlib.h>
int main(void) {
  int *p = malloc(sizeof(int));
  /*@ assert \freeable(p); */
  free(p);
  return 0;
}
