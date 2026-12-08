/* Issue 61 (SymbolicLocs_core, bug_recursive_start_stale).
   Concretely true: rec(1) points p to its own x or y and stores 5 there;
   rec(0) writes 7 through a copy q of p and reads *p, so res == 7 and
   main returns 1, for both values of nd.
   Native Eva (-eva-domains symbolic-locations -eva-unroll-recursive-calls 2):
   start_call removes keys by syntax only; the key *p -> {5}, whose zone
   covers the caller's x and y, survives the start of the recursive call,
   is not killed by *q = 7 (written through the shadow bases), and makes
   the true assertion res == 7 Invalid. */
#include <stdio.h>
volatile int nd;
int *p;
int res;
void rec(int n) {
  int x, y;
  if (n == 0) {
    int *q = p;
    *q = 7;
    res = *p;
    return;
  }
  x = 1; y = 1;
  p = nd ? &x : &y;
  *p = 5;
  rec(n - 1);
}
int main(void) {
  rec(1);
  printf("res=%d\n", res);
  /*@ assert reach: res == 7; */
  return res == 7;
}
