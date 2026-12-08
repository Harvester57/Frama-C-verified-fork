/* #48 variant: the pointer is redirected inside a loop whose condition is
   tainted, and the loop is unrolled (-eva-slevel 10).
   Concretely x is 42 iff secret <= 0: x is tainted. */
volatile int v;
int secret, x, y;

int main(void) {
  secret = v;
  /*@ taint secret; */
  int *p = &x;
  int i = 0;
  while (i < secret && i < 3) {
    p = &y;
    i++;
  }
  *p = 42;
  /*@ check defect: !\tainted(x); */
  return 0;
}
