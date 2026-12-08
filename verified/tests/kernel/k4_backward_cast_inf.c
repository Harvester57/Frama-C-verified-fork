/* Issue #4 (Fval_core): Float_interval.backward_cast (Double -> Single) drops
   +/-INFINITY when reducing the double operand of a float cast.

   Run with -warn-special-float none, so that infinite doubles are legitimate
   values. Concretely true: v may hold +INFINITY; then (float)d is +INFINITY,
   which is > 0, so the branch is taken with d == INFINITY: the assertion
   "d != INFINITY" is FALSE in that execution and must not be proven valid.
   The assertion after the branch holds in every execution (d is not NaN:
   a NaN fails the comparison and skips the branch, and d itself is only
   read). */
#include <math.h>

volatile double v;

int main(void)
{
  double d = v;
  int r = 0;
  if ((float)d > 0.0f) {
    /*@ assert d != INFINITY; */
    r = 1;
  }
  /*@ assert r == 0 || r == 1; */
  return r;
}
