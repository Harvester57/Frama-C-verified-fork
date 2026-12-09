// DEFECT: bug_logic_array_gmp_only
// ROLE: control
// ISSUE: 264
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int main(void) {
  int a[2] = {1, 2};
  int b[2] = {1, 2};
  /*@ assert a == b; */
  return 0;
}
