/* #34 variant: the ACSL taint annotation is in g, called by f. The first
   call to f reuses the Mem_exec result of an earlier direct call to g, so g's
   annotation is not re-executed while f is analysed.
   Concretely every call to g taints gv: gv is tainted after the second f(). */
volatile int v;
int gv, x;

void g(void) {
  /*@ taint gv; */
}

void f(void) {
  g();
  x = 1;
}

int main(void) {
  gv = v;
  g();
  gv = 0;
  gv = v;
  f();
  gv = 0;
  gv = v;
  f();
  /*@ check defect: !\tainted(gv); */
  /*@ check control: !\tainted(x); */
  return 0;
}
