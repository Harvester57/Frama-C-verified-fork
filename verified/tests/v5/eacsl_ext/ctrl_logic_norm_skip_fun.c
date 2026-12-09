// DEFECT: bug_logic_norm_skip_fun
// ROLE: control
// ISSUE: 263
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int main(void) {
  int a[3] = {1, -2, 3};
  /*@ assert \numof(0, 2, \lambda integer k; a[k] > 0) == 2; */
  return 0;
}
