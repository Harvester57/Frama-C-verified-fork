/* #48 variant: the else branch of the tainted test holds an untainted
   nested split, so three traces reach the post-dominator (-eva-slevel 10).
   Concretely x is 42 iff secret == 0: x is tainted. z depends only on u. */
volatile int v;
int secret, u, x, y, z;

int main(void) {
  secret = v;
  /*@ taint secret; */
  u = v;
  int *p = &x;
  if (secret) {
    p = &y;
  } else {
    if (u) z = 1; else z = 2;
  }
  *p = 42;
  /*@ check defect: !\tainted(x); */
  return 0;
}
