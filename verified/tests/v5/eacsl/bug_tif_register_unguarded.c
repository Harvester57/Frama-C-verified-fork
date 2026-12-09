// DEFECT: bug_tif_register_unguarded
// ROLE: bug
// ACSL: pass
// OBSERVED: ub
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int *p = NULL;
  /*@ assert (p != \null ? *p : 0) == 0; */
  return 0;
}
