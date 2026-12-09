// DEFECT: bug_at_multivar_transpose
// ROLE: control
// ISSUE: 256
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int main(void) {
  int a[2][3] = { { 0, 1, 0 }, { 0, 0, 0 } };
L:
  a[0][1] = 0;
  /*@ assert \forall integer i; 0 <= i < 2 ==>
        \forall integer j; 0 <= j < 3 ==>
        \at(a[i][j], L) == (i == 0 && j == 1 ? 1 : 0); */
  return 0;
}
