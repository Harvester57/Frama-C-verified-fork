// DEFECT: bug_global_const_mark_ro
// ROLE: bug
// ISSUE: 268
// FLAGS: none
// ACSL: pass
// OBSERVED: fail
const int x = 42;
int main(void) {
  /*@ assert \valid_read(&x); */
  return 0;
}
