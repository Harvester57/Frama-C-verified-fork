// DEFECT: bug_continue_switch_leak
// ROLE: control
// ISSUE: 258
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
int main(void) {
  int *p = 0;
  int i = 0;
  while (i < 1) {
    int a = 42;
    p = &a;
    i++;
    if (i == 1) continue;
  }
  /*@ assert \valid(p); */
  return 0;
}
