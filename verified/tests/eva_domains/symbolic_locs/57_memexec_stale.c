/* Issue 57 (SymbolicLocs_core, bug_memexec_stale_reuse).
   Concretely true: f only writes x through g; after t[0] = t[1] = &y the
   cell t[i] holds &y, so r == &y, and the end of main is reached (the
   program prints ok=1 for both values of nd).
   Native Eva (-eva-domains symbolic-locations, Mem_exec on by default):
   the second call to f is replayed from the Mem_exec cache, D.reuse puts
   back the cached key t[i] -> {&x} although t has been overwritten since;
   the product with cvalue ({&y}) is empty and the rest of main is dead. */
#include <stdio.h>
volatile int nd;
int *t[2];
int *g;
int i;
void f(void) { *g = 1; }
int main(void) {
  int x = 0, y = 0;
  i = nd ? 0 : 1;
  g = &x;
  t[0] = 0; t[1] = 0;
  t[i] = &x;
  f();
  t[0] = &y; t[1] = &y;
  f();
  int *r = t[i];
  /*@ assert stale_r: r == &y; */
  int ok = (r == &y);
  printf("ok=%d\n", ok);
  /*@ assert reach: \true; */
  return ok;
}
