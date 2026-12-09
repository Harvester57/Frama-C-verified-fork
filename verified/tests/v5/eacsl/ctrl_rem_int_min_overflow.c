// DEFECT: bug_rem_int_min_overflow
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  volatile int vx = INT_MIN, vy = -3;
  int x = vx, y = vy;
  /*@ assert x % y == -2; */
  return 0;
}
