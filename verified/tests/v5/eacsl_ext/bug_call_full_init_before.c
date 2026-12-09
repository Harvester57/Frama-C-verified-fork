// DEFECT: bug_call_full_init_before
// ROLE: bug
// ISSUE: 259
// FLAGS: none
// ACSL: fail
// OBSERVED: pass
/*@ requires \initialized(p); */
int foo(int *p) { return *p; }
int main(void) {
  int x;
  x = foo(&x);
  return 0;
}
