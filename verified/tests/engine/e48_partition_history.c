/* #48 variant: -eva-partition-history 2 without slevel keeps the two traces
   of the one-sided tainted test apart past its post-dominator.
   Concretely x is 42 iff secret == 0: x is tainted. */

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
