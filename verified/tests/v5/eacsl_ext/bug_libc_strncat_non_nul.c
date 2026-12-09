// DEFECT: bug_libc_strncat_non_nul
// ROLE: bug
// ISSUE: 279
// FLAGS: none
// ACSL: pass
// OBSERVED: fail
#include <string.h>
int main(void) {
  char dest[10] = "hi";
  char src[3] = {'a', 'b', 'c'};
  strncat(dest, src, 3);
  /*@ assert \initialized(dest + (0..5)); */
  return 0;
}
