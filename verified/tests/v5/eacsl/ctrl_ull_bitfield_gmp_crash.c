// DEFECT: bug_ull_bitfield_gmp_crash
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  struct { unsigned a : 31; } s;
  s.a = 5;
  /*@ assert s.a + 1 == 6; */
  return 0;
}
