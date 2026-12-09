// DEFECT: bug_tif_register_unguarded
// ROLE: bug
// ACSL: pass
// OBSERVED: miscompile
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int x = 1;
  /*@ assert (x > 0 ? 1 : (\let l = x; l)) == 1; */
  return 0;
}
