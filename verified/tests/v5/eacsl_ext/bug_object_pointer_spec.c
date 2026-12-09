// DEFECT: bug_object_pointer_spec
// ROLE: bug
// ISSUE: 277
// FLAGS: none
// ACSL: pass
// OBSERVED: fail
int main(void) {
  const char *s = "abc";
  /*@ assert \object_pointer((int *)0); */
  /*@ assert \object_pointer(s); */
  return 0;
}
