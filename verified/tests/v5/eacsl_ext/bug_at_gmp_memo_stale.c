// DEFECT: bug_at_gmp_memo_stale
// ROLE: bug
// ISSUE: 257
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
#include <limits.h>
int main(void) {
  long long x = 0;
  /*@ ensures x == \old(x + LLONG_MAX) - LLONG_MAX + 1; */
  x = x + 1;
  /*@ ensures x == \old(x + LLONG_MAX) - LLONG_MAX + 2; */
  x = x + 1;
  return 0;
}
