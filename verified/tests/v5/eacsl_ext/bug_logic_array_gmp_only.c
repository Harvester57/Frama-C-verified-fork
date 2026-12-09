// DEFECT: bug_logic_array_gmp_only
// ROLE: bug
// ISSUE: 264
// FLAGS: -F -e-acsl-O-gmp-only
// ACSL: pass
// OBSERVED: ub
int main(void) {
  int a[2] = {1, 2};
  int b[2] = {1, 2};
  /*@ assert a == b; */
  return 0;
}
