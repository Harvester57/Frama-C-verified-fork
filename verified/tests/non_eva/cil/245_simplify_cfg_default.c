/* Issue #245: cfg.ml -simplify-cfg only orders default last when Default is the
 * head label of its statement; 'case 1: default:' hijacks case 2.
 * Concretely f(2) returns 20, not 10. */
int f(int x) {
  int r = 0;
  switch (x) {
  case 1:
  default:
    r = 10;
    break;
  case 2:
    r = 20;
    break;
  }
  return r;
}

int main(void) {
  int r = f(2);
  /*@ assert r == 20; */
  return r;
}
