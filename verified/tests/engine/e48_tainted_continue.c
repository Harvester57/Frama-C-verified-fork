/* #48 variant: a tainted continue inside an untainted unrolled loop; the
   write through the pointer follows the loop (-eva-slevel 10).
   Concretely x is 42 iff secret == 0: x is tainted. */

volatile int v;
int secret, x, y, z;

int main(void) {
  secret = v;
  /*@ taint secret; */
  int *p = &x;
  for (int i = 0; i < 3; i++) {
    if (secret) {
      p = &y;
      continue;
    }
    z++;
  }
  *p = 42;
  /*@ check defect: !\tainted(x); */
  return 0;
}
