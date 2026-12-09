// DEFECT: bug_inductive_div_invert
// ROLE: bug
// ISSUE: 261
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
/*@
  inductive half_odd(integer n) {
    case c: \forall integer k; k >= 0 && k % 2 == 1 ==> half_odd(k / 2);
  }
*/
int main(void) {
  /*@ assert !half_odd(1); */
  return 0;
}
