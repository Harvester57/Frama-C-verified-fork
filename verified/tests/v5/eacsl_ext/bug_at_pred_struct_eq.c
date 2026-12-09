// DEFECT: bug_at_pred_struct_eq
// ROLE: bug
// ISSUE: 255
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
int main(void) {
  int x = 0;
  /*@ ensures \old(x == 0) ==> \false; */
  x = 1;
  /*@ ensures \old(x == 0) ==> x == 2; */
  x = 2;
  return 0;
}
