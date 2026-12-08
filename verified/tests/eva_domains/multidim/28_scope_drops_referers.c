/* Issue #28: eva_domain_scope drops untracked bound variable's referers.
 * Concretely a[3] == 7 is true after i = 5.
 * Native multidim marks r == 7 Dead/Invalid; verified-multidim stays sound. */
int main(void) {
  int a[10] = {0};
  int i = 3;
  a[i] = 7;
  /*@ eva_domain_scope multidim, a; */
  i = 5;
  int r = a[3];
  /*@ assert r == 7; */
  return r;
}
