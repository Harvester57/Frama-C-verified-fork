// DEFECT: bug_exists_conjunct_dropped
// ROLE: bug
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  /*@ assert \exists integer i; 0 <= i <= 1 && i == 100 && i >= 0; */
  return 0;
}
