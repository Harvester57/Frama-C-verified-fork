/* #48 variant: the one-sided tainted test is inside an outer loop, so the
   post-dominator is reached once per unrolled iteration (-eva-slevel 10).
   Concretely x is 42 iff secret == 0 on the last iteration: x is tainted. */
volatile int v;
int secret, x, y;

int main(void) {
  secret = v;
  /*@ taint secret; */
  for (int i = 0; i < 3; i++) {
    int *p = &x;
    x = 0;
    if (secret) {
      p = &y;
    }
    *p = 42;
  }
  /*@ check defect: !\tainted(x); */
  return 0;
}
