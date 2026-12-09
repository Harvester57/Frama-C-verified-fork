// DEFECT: bug_logic_fn_memo_ival
// ROLE: control
// ISSUE: 260
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
/*@ predicate p(integer x) = (x + 10) < 100; */
int main(void) {
  unsigned int u = 4294967295U;
  /*@ assert p(u); */
  return 0;
}
