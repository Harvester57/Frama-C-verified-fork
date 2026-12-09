// DEFECT: bug_object_pointer_spec
// ROLE: control
// ISSUE: 277
// FLAGS: none
// ACSL: pass
// OBSERVED: pass
int main(void) {
  char s[4] = "abc";
  char *p = s;
  /*@ assert \object_pointer(p); */
  return 0;
}
