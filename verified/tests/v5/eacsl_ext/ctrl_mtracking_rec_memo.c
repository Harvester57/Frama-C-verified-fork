// DEFECT: bug_mtracking_rec_memo
// ROLE: control
// ISSUE: 266
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int *rot(int n, int *a, int *b, int *c) {
  if (n == 0) return a;
  return rot(n - 1, b, c, a);
}
int main(void) {
  int x = 1, y = 2, z = 3;
  int *p = rot(0, &x, &y, &z);
  /*@ assert \valid(p); */
  return 0;
}
