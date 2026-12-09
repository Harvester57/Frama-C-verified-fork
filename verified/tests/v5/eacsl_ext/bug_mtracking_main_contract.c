// DEFECT: bug_mtracking_main_contract
// ROLE: bug
// ISSUE: 267
// FLAGS: none
// ACSL: pass
// OBSERVED: fail
int g = 1;
/*@ ensures \valid(&g); */
int main(void) {
  return 0;
}
