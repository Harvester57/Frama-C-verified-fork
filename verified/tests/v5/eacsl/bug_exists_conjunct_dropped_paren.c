// DEFECT: bug_exists_conjunct_dropped
// ROLE: bug
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int x5 = 5;
  /*@ assert \exists integer i; 2 <= i <= 3 && (i == 100 && x5 >= i); */
  (void)x5;
  return 0;
}
