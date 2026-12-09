// DEFECT: bug_string_memcmp_overlap
// ROLE: bug
// ISSUE: 281
// FLAGS: --libc-replacements -F -e-acsl-full-mtracking
// ACSL: pass
// OBSERVED: fail
#include <string.h>
int main(void) {
  char a[4] = "abcd";
  return memcmp(a, a, 4);
}
