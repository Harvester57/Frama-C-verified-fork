// DEFECT: bug_at_pred_struct_eq
// ROLE: control
// ISSUE: 255
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
int main(void) {
  int x = 0;
  /*@ ensures \old(x == 0) ==> \false; */
  x = 1;
  /*@ ensures \old(x == 0 && 1 == 1) ==> x == 2; */
  x = 2;
  return 0;
}
