// DEFECT: bug_inductive_hyp_order
// ROLE: control
// ISSUE: 262
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
/*@
  inductive P(integer x, integer tag) {
    case c0: P(0, 0);
    case c1: \forall integer x; 10 / x == 2 ==> P(x, 1);
  }
*/
int main(void) {
  /*@ assert !P(1, 2); */
  return 0;
}
