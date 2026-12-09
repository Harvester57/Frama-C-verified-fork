// DEFECT: bug_continue_switch_leak
// ROLE: bug
// ISSUE: 258
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
int main(void) {
  int *p = 0;
  int i = 0;
  while (i < 1) {
    int a = 42;
    p = &a;
    i++;
    switch (i) {
      case 1: continue;
    }
  }
  /*@ assert \valid(p); */
  return 0;
}
