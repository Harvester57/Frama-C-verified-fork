// DEFECT: bug_rte_array_cmp_skip
// ROLE: bug
// ISSUE: 269
// FLAGS: none
// ACSL: fail
// OBSERVED: ub
int main(void) {
  int a[2][2] = {{1, 2}, {3, 4}}, b[2] = {1, 2};
  int d = 0;
  /*@ assert a[1 / d] == b; */
  return 0;
}
