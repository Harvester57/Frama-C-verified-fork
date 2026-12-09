// DEFECT: bug_range_size_stale_n2
// ROLE: bug
// ACSL: fail
// OBSERVED: ub
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int *p = malloc(8);
  int hi = 1;
  /*@ assert \valid(p + (-4611686018427387905 .. hi)); */
  free(p);
  return 0;
}
