// DEFECT: bug_string_memcmp_overlap
// ROLE: control
// ISSUE: 281
// FLAGS: --libc-replacements -F -e-acsl-full-mtracking
// ACSL: pass
// OBSERVED: pass
#include <string.h>
int main(void) {
  char a[4] = "abcd", b[4] = "abcd";
  return memcmp(a, b, 4);
}
