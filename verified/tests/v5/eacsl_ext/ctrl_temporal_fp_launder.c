// DEFECT: bug_temporal_fp_launder
// ROLE: control
// ISSUE: 272
// FLAGS: --temporal -F -e-acsl-full-mtracking
// ACSL: fail
// OBSERVED: fail
#include <stdlib.h>
int *id(int *x) { return x; }
int main(void) {
  int *p = malloc(sizeof(int));
  int *q = p;
  free(p);
  int *r = malloc(sizeof(int));
  int *dangling = id(q);
  /*@ assert \valid(dangling); */
  free(r);
  return 0;
}
