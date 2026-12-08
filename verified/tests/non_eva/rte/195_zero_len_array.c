/* Issue #195: RTE emits no upper bound or mem_access alarm on zero-length
 * array member s.a[i]. Verified RTE emits the mem_access validity alarm. */
struct S {
  int n;
  int a[0];
};

int f(int i) {
  struct S s;
  s.n = 0;
  s.a[i] = 1;
  return s.a[i];
}
