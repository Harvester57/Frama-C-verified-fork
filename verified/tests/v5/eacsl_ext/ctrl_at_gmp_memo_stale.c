// DEFECT: bug_at_gmp_memo_stale
// ROLE: control
// ISSUE: 257
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
int main(void) {
  int x = 0;
  /*@ ensures x == \old(x + 1); */
  x = x + 1;
  /*@ ensures x == \old(x + 2); */
  x = x + 1;
  return 0;
}
