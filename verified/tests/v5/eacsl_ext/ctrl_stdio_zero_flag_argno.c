// DEFECT: bug_stdio_zero_flag_argno
// ROLE: control
// ISSUE: 280
// FLAGS: --validate-format-strings -F -e-acsl-full-mtracking
// ACSL: fail
// OBSERVED: fail
#include <stdio.h>
int main(void) {
  char buf[64];
  snprintf(buf, sizeof(buf), "%d %4d", 1, (void *)0);
  return 0;
}
