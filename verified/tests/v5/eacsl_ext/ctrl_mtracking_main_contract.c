// DEFECT: bug_mtracking_main_contract
// ROLE: control
// ISSUE: 267
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int g = 1;
/*@ ensures \valid(&g); */
int f(void) {
  return 0;
}
int main(void) {
  return f();
}
