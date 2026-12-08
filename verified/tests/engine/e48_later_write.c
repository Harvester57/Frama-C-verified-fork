/* #48 variant: the write through the pointer happens several statements
   after the post-dominator of the tainted test (-eva-slevel 10).
   Concretely x is 42 iff secret == 0: x is tainted; a and b are constants. */
volatile int v;
int secret, x, y, a, b;

int main(void) {
  secret = v;
  /*@ taint secret; */
  int *p = &x;
  if (secret) {
    p = &y;
  }
  a = 1;
  b = 2;
  *p = 42;
  /*@ check defect: !\tainted(x); */
  /*@ check control_a: !\tainted(a); */
  return 0;
}
