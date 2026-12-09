// DEFECT: bug_libc_strncat_non_nul
// ROLE: control
// ISSUE: 279
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
#include <string.h>
int main(void) {
  char dest[10] = "hi";
  char src[4] = "abc";
  strncat(dest, src, 3);
  /*@ assert \initialized(dest + (0..5)); */
  return 0;
}
