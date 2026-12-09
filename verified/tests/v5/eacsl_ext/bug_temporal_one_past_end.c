// DEFECT: bug_temporal_one_past_end
// ROLE: bug
// ISSUE: 270
// FLAGS: --temporal
// ACSL: pass
// OBSERVED: fail
int main(void) {
  int a[4] = {1, 2, 3, 4};
  int *end = a + 4;
  int *last = end - 1;
  /*@ assert \valid(last); */
  return 0;
}
