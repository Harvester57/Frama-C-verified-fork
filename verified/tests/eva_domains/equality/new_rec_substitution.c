/* Candidate new defect (not catalogued, not filed): the native equality
   domain ignores the variable substitution of recursive calls in
   finalize_call, so a callee write into the caller frame through a pointer
   does not invalidate the caller's equalities.

   Concretely: t is 1 or 2 and f(1, t, t, &dummy) has a == b. It calls
   f(0, a, b, &a), which stores 99 into the caller's a. Back in the caller
   a is 99 and b is 1 or 2, so d = a - b is 97 or 98: the assertion
   d >= 97 holds in every execution; the program prints d=97 (with v == 0).

   Native Eva (-eva-domains equality, -eva-equality-through-calls formals or
   none, -eva-unroll-recursive-calls 2): at the recursive call Eva renames
   the caller frame's variables (Eval.recursion.substitution); the callee's
   write *p = 99 lands in the modified zone under the renamed base of a,
   finalize_call (equality_domain.ml:501-515) kills the caller's [pre] with
   that zone, so {a = b} survives; a is evaluated through b as {1; 2}, d as
   {-1; 0; 1}, and the true assertion gets status invalid. This is distinct
   from #22: a is a formal, never written in the caller frame, so the
   Memory_zone.diff of leave_scope plays no part. */
#include <stdio.h>
volatile int v;
int dummy;
void f(int n, int a, int b, int *p) {
  if (a == b) {
    if (n > 0) {
      f(n - 1, a, b, &a);
      int d = a - b;
      /*@ assert d >= 97; */
      printf("d=%d\n", d);
    } else {
      *p = 99;
    }
  }
}
int main(void) {
  int t = v ? 1 : 2;
  f(1, t, t, &dummy);
  return 0;
}
