// DEFECT: bug_ull_bitfield_gmp_crash
// ROLE: bug
// ACSL: pass
// OBSERVED: crash
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  struct { unsigned long long a : 40; } s;
  s.a = 5;
  /*@ assert s.a + 1 == 6; */
  return 0;
}
