// DEFECT: bug_tif_register_unguarded
// ROLE: bug
// ACSL: pass
// OBSERVED: ub
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int t[3] = {0, 0, 0};
  int i = 100000000;
  /*@ assert (0 <= i < 3 ? t[i] : 0) == 0; */
  (void)t;
  return 0;
}
