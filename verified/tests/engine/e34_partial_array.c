/* #34 variant (cache key): f taints a[1] only. Before the second call the
   caller taints a[0], which f does not touch; a cache hit that copied f's
   first output for the whole base a would drop that taint.
   Concretely a[0] is tainted after the second call. */
volatile int v;
int a[2], s, x;

void f(void) {
  /*@ taint a[1]; */
  x = 1;
}

int main(void) {
  s = v;
  /*@ taint s; */
  f();
  a[0] = s;
  f();
  /*@ check defect: !\tainted(a[0]); */
  /*@ check control: !\tainted(x); */
  return 0;
}
