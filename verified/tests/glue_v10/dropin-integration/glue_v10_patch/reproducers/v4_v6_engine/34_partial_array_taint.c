/* Reproducer for #34 (e34_partial_array shape): f taints a[1] only. Before the
   second call the caller taints a[0], which f does not touch; extended Mem_exec
   cache-key bases (c_in U logic_written) prevent unsound cache reuse from
   dropping caller taint on a[0]. */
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
