// DEFECT: bug_tif_register_unguarded
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int x = 0;
  int *p = &x;
  /*@ assert (p != \null ? *p : 1) == 0; */
  return 0;
}
