// DEFECT: bug_runtime_shadow_misaligned
// ROLE: control
// ACSL: pass
// OBSERVED: pass
// EXTRA: -e -fsanitize=undefined -l -fsanitize=undefined
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  int x = 1;
  /*@ assert x == 1; */
  return 0;
}
