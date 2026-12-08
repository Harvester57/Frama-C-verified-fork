/* Issue #27: i-- at 0u wraps to UINT_MAX, invalidating symbolic bound i.
 * Concretely a[0] == 7 is true.
 * Native multidim shifts symbolic bound in Z and marks r == 7 Dead/Invalid. */
int main(void) {
  int a[10] = {0};
  unsigned i = 0u;
  a[i] = 7;
  i--;
  int r = a[0];
  /*@ assert r == 7; */
  return r;
}
