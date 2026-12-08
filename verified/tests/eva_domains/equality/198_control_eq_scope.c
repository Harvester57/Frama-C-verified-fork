/* Control for issue #198 (scope): all pointer reads happen while y is live.

   Concretely: q = p and r = q execute inside y's block, so when r == &y,
   p == &y holds in every execution with zero dangling-pointer alarms.

   cvalue alone leaves ok == 1 Unknown because reducing r to &y does not
   narrow p ({&x; &y}); verified-equality propagates the reduction through
   {p, q, r} and proves ok == 1 Valid with zero dangling alarms. */
volatile int nd;
int x;
int main(void) {
  int *p, *q;
  int ok = 0;
  {
    int y = 1;
    p = nd ? &y : &x;
    q = p;
    int *r = q;
    if (r == &y) {
      ok = (p == &y);
      /*@ assert ok == 1; */
    }
  }
  return ok;
}
