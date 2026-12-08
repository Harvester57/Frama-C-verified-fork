/* Issue #22 (Equality_core, bug_recursive_unscope_diff): a recursive call
   writes a caller local through a pointer; the native domain loses that
   write from its modified zone at scope exit.

   Concretely: f(1, &dummy) sets x to 1 or 2 and y = x, then calls f(0, &x),
   which stores 99 into the caller's x. Back in the caller x is 99 and y is
   1 or 2, so out_diff = x - y is 97 or 98, never 0: the assertion holds and
   the program prints out_diff=97 (with v == 0).

   Native Eva (-eva-domains equality, default -eva-equality-through-calls
   formals, -eva-unroll-recursive-calls 2): leave_scope subtracts the
   callee's locals from the modified zone (Memory_zone.diff,
   equality_domain.ml:261-265, 282-288), so finalize_call (501-515) does not
   kill x == y in the caller; x - y is evaluated as 0 and the analysis
   reaches bottom without alarm. */
#include <stdio.h>
volatile int v;
int out_diff;
void f(int n, int *p) {
  int x = v ? 1 : 2;
  int y = x;
  if (n > 0) {
    f(n - 1, &x);
    out_diff = x - y;
    /*@ assert out_diff != 0; */
    printf("out_diff=%d\n", out_diff);
  } else {
    *p = 99;
  }
}
int main(void) {
  int dummy = 0;
  f(1, &dummy);
  return 0;
}
