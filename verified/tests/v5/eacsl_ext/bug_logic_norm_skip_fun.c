// DEFECT: bug_logic_norm_skip_fun
// ROLE: bug
// ISSUE: 263
// FLAGS: none
// ACSL: pass
// OBSERVED: crash
/*@
  logic integer count_pos(int *a, integer n) =
    \numof(0, n - 1, \lambda integer k; a[k] > 0);
*/
int main(void) {
  int a[3] = {1, -2, 3};
  /*@ assert count_pos(&a[0], 3) == 2; */
  return 0;
}
