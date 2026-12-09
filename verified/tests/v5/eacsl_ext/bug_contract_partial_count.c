// DEFECT: bug_contract_partial_count
// ROLE: bug
// ISSUE: 254
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
/*@
  behavior b1: assumes x == 1;
  behavior b2: assumes x >= 0;
  behavior b3: assumes x == 2;
  behavior b4: assumes x < 0;
  disjoint behaviors b1, b2, b3;
*/
void f_disj(int x) { (void)x; }
int main(void) {
  f_disj(1);
  return 0;
}
