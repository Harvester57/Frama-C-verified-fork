/* #48 variant: the post-dominator of the tainted test is the return of the
   callee; the caller writes through the returned pointer (-eva-slevel 10).
   Concretely x is 42 iff secret == 0: x is tainted. */
volatile int v;
int secret, x, y;

int *choose(void) {
  int *p = &x;
  if (secret) {
    p = &y;
  }
  return p;
}

int main(void) {
  secret = v;
  /*@ taint secret; */
  int *r = choose();
  *r = 42;
  /*@ check defect: !\tainted(x); */
  return 0;
}
