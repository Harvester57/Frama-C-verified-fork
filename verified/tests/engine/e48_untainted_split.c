/* #48 precision control: a one-sided test on an untainted condition with
   -eva-slevel 10. Nothing depends on secret, so x is untainted and the
   engine must not merge (no tainted scope is closed). */
volatile int v;
int secret, u, x, y;

int main(void) {
  secret = v;
  /*@ taint secret; */
  u = v;
  int *p = &x;
  if (u) {
    p = &y;
  }
  *p = 42;
  /*@ check control: !\tainted(x); */
  return 0;
}
