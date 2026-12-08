/* Issue #26: Bound.of_exp ignores unsigned modulo 2^32 wraparound.
 * i = 1u; i + 4294967295u == 0u, so a[0] == 7 is concretely true.
 * Native multidim marks r == 7 Dead/Invalid; verified-multidim stays sound. */
int main(void) {
  int a[10] = {0};
  unsigned i = 1u;
  a[i + 4294967295u] = 7;
  int r = a[0];
  /*@ assert r == 7; */
  return r;
}
