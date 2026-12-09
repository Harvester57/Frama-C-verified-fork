// DEFECT: bug_runtime_shadow_misaligned
// ROLE: bug
// ACSL: pass
// OBSERVED: ubsan
// EXTRA: -e -fsanitize=undefined -l -fsanitize=undefined
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int main(void) {
  char buf[9];
  memset(buf, 0, sizeof buf);
  /*@ assert \initialized(&buf[1] + (0 .. 7)); */
  return 0;
}
