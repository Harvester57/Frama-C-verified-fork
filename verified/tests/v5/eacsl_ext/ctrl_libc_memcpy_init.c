// DEFECT: bug_libc_memcpy_init
// ROLE: control
// ISSUE: 278
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
struct S { int a; int b; };
int main(void) {
  struct S s1;
  s1.a = 1;
  /*@ assert \initialized(&s1.b); */
  return 0;
}
