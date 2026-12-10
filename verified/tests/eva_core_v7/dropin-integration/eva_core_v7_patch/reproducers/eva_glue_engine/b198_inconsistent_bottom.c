/* #198 silent Bottom variant: both pointed locals are dead at the read, so
   cvalue emits an invalid !\dangling(&q) alarm; native equality silently drops
   it via Alarmset.inter Inconsistent. */
volatile int nd;
int *p, *q, r;
int main(void) {
  {
    int y = 1, z = 2;
    p = nd ? &y : &z;
    q = p;
  }
  r = *q;
  return r;
}
