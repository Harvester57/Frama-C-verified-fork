// DEFECT: bug_quantif_guard_stale_bound
// ROLE: control
// ACSL: pass
// OBSERVED: pass
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  /*@ assert \forall long long i; 0 <= i <= 10 ==> i >= 0; */
  return 0;
}
