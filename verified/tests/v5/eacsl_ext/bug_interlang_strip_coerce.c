// DEFECT: bug_interlang_strip_coerce
// ROLE: bug
// ISSUE: 265
// FLAGS: -F -e-acsl-interlang
// ACSL: fail
// OBSERVED: pass
int main(void) {
  int x = -1;
  unsigned int u = 4294967295U;
  /*@ assert (1 ? x : 3000000000L) == u; */
  return 0;
}
