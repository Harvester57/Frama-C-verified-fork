/* Issue 60 (SymbolicLocs_core, bug_recursive_finalize_stale).
   Concretely true: rec(1) sets p to &x or &y of its own frame, rec(0)
   stores 7 there through g, the caller then writes 9 to both x and y and
   reads *g, so res == 9 and main returns 1, for both values of nd.
   Native Eva (-eva-domains symbolic-locations -eva-unroll-recursive-calls 2):
   finalize_call ignores the recursion; a key created by the inner instance
   (*g -> {7}, zone on the caller's x and y through their shadow copies)
   survives the return and contradicts x = 9; y = 9; the end of rec and of
   main is lost with 0 alarms. */
#include <stdio.h>
volatile int nd;
int *p;
int *g;
int res;
void rec(int n) {
  int x, y;
  x = 1; y = 1;
  if (n == 0) {
    g = p;
    *g = 7;
    return;
  }
  p = nd ? &x : &y;
  rec(n - 1);
  x = 9; y = 9;
  res = *g;
}
int main(void) {
  rec(1);
  /*@ assert final_res: res == 9; */
  printf("res=%d\n", res);
  /*@ assert reach: \true; */
  return res == 9;
}
