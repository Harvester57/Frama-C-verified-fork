// DEFECT: bug_exists_conjunct_dropped
// ROLE: control
// ACSL: fail
// OBSERVED: fail
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  /*@ assert \exists integer i; 0 <= i <= 1 && i == 100; */
  return 0;
}
