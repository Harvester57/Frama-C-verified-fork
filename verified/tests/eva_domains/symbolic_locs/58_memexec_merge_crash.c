/* Issue 58 (SymbolicLocs_core, bug_memexec_merge_crash).
   Concretely true: the program is defined for both values of nd; after
   t[i] = &y the cell t[i] holds &y, so r == &y and main returns 1.
   Native Eva (-eva-domains symbolic-locations, Mem_exec on): at the second
   call to f, the current state binds t[i] -> {&y} and the cached output
   binds t[i] -> {&x}; K2V.merge has decide = assert false, and Frama-C
   aborts with "Assertion failed" at symbolic_locs.ml:62 (exit code 125). */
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
  t[i] = &y;
  f();
  int *r = t[i];
  /*@ assert merge_r: r == &y; */
  int ok = (r == &y);
  printf("ok=%d\n", ok);
  /*@ assert reach: \true; */
  return ok;
}
