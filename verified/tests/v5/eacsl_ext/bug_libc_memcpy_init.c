// DEFECT: bug_libc_memcpy_init
// ROLE: bug
// ISSUE: 278
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
#include <string.h>
struct S { int a; int b; };
int main(void) {
  struct S s1;
  s1.a = 1;
  struct S s2;
  memcpy(&s2, &s1, sizeof(struct S));
  /*@ assert \initialized(&s2.b); */
  return 0;
}
