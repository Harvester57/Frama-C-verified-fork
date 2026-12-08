/* Issue #30: Bound.linearity ignores indices inside AddrOf/StartOf.
 * Concretely a[5] == 0 (initialized global) after j = 5.
 * Native multidim reads Bottom and marks assertion Dead. */
int a[10];
int b[10];

int main(void) {
  int j = 2;
  a[&b[j] - &b[0]] = 7;
  j = 5;
  int x = a[&b[j] - &b[0]];
  /*@ assert x == 0; */
  return x;
}
