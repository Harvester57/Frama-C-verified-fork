/* #48 variant: the post-dominator of the tainted test is a call whose
   callee writes through the pointer (-eva-slevel 10).
   Concretely x is 42 iff secret == 0: x is tainted. */
volatile int v;
int secret, x, y;

void store(int *q) { *q = 42; }

int main(void) {
  secret = v;
  /*@ taint secret; */
  int *p = &x;
  if (secret) {
    p = &y;
  }
  store(p);
  /*@ check defect: !\tainted(x); */
  return 0;
}
