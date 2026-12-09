// DEFECT: bug_interlang_strip_coerce
// ROLE: control
// ISSUE: 265
// FLAGS: -F -e-acsl-interlang -F -e-acsl-O-no-smart-il
// ACSL: fail
// OBSERVED: fail
int main(void) {
  int x = -1;
  unsigned int u = 4294967295U;
  /*@ assert (1 ? x : 3000000000L) == u; */
  return 0;
}
