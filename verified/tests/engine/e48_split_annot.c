/* #48 variant: a //@ split annotation on the tainted condition keeps the
   two traces apart (-eva-slevel 10). Concretely x is 42 iff secret == 0:
   x is tainted. */

volatile int v;
int secret, x, y;

int main(void) {
  secret = v;
  /*@ taint secret; */
  x = 0;
  y = 0;
  int *p = &x;
  /*@ split secret != 0; */
  if (secret) {
    p = &y;
  }
  *p = 42;
  /*@ check defect: !\tainted(x); */
  return 0;
}
