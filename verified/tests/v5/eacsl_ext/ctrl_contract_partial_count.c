// DEFECT: bug_contract_partial_count
// ROLE: control
// ISSUE: 254
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
/*@
  behavior b1: assumes x == 1;
  behavior b2: assumes x >= 0;
  behavior b3: assumes x == 2;
  disjoint behaviors b1, b2, b3;
*/
void f_disj(int x) { (void)x; }
int main(void) {
  f_disj(1);
  return 0;
}
