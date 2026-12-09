// DEFECT: bug_temporal_lifo_vla
// ROLE: bug
// ISSUE: 271
// FLAGS: --temporal
// ACSL: pass
// OBSERVED: fail
int main(void) {
  int n = 4;
  int a[n];
  a[0] = 1;
  /*@ assert \valid(&a[0]); */
  return 0;
}
