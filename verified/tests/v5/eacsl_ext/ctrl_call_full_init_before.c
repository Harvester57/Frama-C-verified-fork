// DEFECT: bug_call_full_init_before
// ROLE: control
// ISSUE: 259
// FLAGS: none
// ACSL: fail
// OBSERVED: fail
/*@ requires \initialized(p); */
int foo(int *p) { return *p; }
int main(void) {
  int x = foo(&x);
  return x;
}
