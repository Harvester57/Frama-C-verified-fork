// DEFECT: bug_runtime_shadow_misaligned
// ROLE: bug
// ACSL: pass
// OBSERVED: ubsan
// EXTRA: -e -fsanitize=undefined -l -fsanitize=undefined
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  long long v = 0;
  /*@ assert \initialized(&v); */
  (void)v;
  return 0;
}
