// DEFECT: bug_quantif_guard_stale_bound
// ROLE: bug
// ACSL: pass
// OBSERVED: ub
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  /*@ assert \forall long long i; LLONG_MAX - 1 <= i <= LLONG_MAX - 1 ==> i > 0; */
  return 0;
}
