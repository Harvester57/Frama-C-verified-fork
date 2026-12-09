// DEFECT: bug_range_size_stale_n2
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int *p = malloc(8);
  int hi = 1;
  /*@ assert \valid(p + (0 .. hi)); */
  free(p);
  return 0;
}
