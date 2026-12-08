/* Issue #25: struct copy copies symbolic bounds without registering destination
 * in bound variable's referer set. Concretely t.a[3] == 7 is true.
 * Native multidim marks the branch Dead (unsound); verified-multidim keeps it reachable. */
struct S { int a[10]; };

int main(void) {
  struct S s = {{0}}, t;
  int i = 3;
  s.a[i] = 7;
  t = s;
  i = 5;
  int r = t.a[3];
  /*@ assert r == 7; */
  return r;
}
