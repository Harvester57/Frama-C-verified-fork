// DEFECT: bug_inductive_div_invert
// ROLE: control
// ISSUE: 261
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
/*@
  inductive half_even(integer n) {
    case c: \forall integer k; k >= 0 && k % 2 == 0 ==> half_even(k / 2);
  }
*/
int main(void) {
  /*@ assert !half_even(1); */
  return 0;
}
