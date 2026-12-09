// DEFECT: bug_temporal_lifo_vla
// ROLE: control
// ISSUE: 271
// FLAGS: --temporal
// ACSL: pass
// OBSERVED: pass
int main(void) {
  int a[4];
  a[0] = 1;
  /*@ assert \valid(&a[0]); */
  return 0;
}
