// DEFECT: bug_temporal_one_past_end
// ROLE: control
// ISSUE: 270
// FLAGS: --temporal
// ACSL: pass
// OBSERVED: pass
int main(void) {
  int a[4] = {1, 2, 3, 4};
  int *end = a + 3;
  int *last = end;
  /*@ assert \valid(last); */
  return 0;
}
