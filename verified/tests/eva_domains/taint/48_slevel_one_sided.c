/* Issue #48 (Taint_core under trace partitioning): with -eva-slevel 2 the
   two traces of a one-sided tainted test stay separate past the
   postdominator, and x is untainted on both.

   Concretely true: when secret == 0, *p = 42 writes x (x == 42); otherwise
   it writes y and x stays 0. So x depends on secret: !\tainted(x) is false,
   and likewise !\tainted(y) is false.

   Native Eva: on the secret == 0 trace the test is popped from
   assume_stmts at *p = 42 and p was never written, so x = 42 is untainted;
   on the other trace x is not written. !\tainted(x) is proved Valid with
   -eva-slevel 2 (Unknown without slevel, where the traces are joined). */

volatile int v;
int secret, x, y;

int main(void) {
  secret = v;
  /*@ taint secret; */
  x = 0;
  y = 0;
  int *p = &x;
  if (secret) {
    p = &y;
  }
  *p = 42;
  /*@ check defect: !\tainted(x); */
  /*@ check control: !\tainted(y); */
  return 0;
}
