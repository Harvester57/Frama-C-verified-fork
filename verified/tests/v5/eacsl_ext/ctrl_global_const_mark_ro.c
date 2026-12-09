// DEFECT: bug_global_const_mark_ro
// ROLE: control
// ISSUE: 268
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int x = 42;
int main(void) {
  /*@ assert \valid_read(&x); */
  return 0;
}
