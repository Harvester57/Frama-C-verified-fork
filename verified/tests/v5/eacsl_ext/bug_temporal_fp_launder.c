// DEFECT: bug_temporal_fp_launder
// ROLE: bug
// ISSUE: 272
// FLAGS: --temporal -F -e-acsl-full-mtracking
// ACSL: fail
// OBSERVED: pass
#include <stdlib.h>
int *id(int *x) { return x; }
int main(void) {
  int *(*fp)(int *) = &id;
  int *p = malloc(sizeof(int));
  int *q = p;
  free(p);
  int *r = malloc(sizeof(int));
  int *dangling = fp(q);
  /*@ assert \valid(dangling); */
  free(r);
  return 0;
}
