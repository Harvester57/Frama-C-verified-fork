/* Control for issue #117: two expressions with the same floating-point
   constant (same bit pattern) are still one key in the verified domain.

   Concretely: a is 1.0 or -1.0; w and t are both a * -0.0, computed before
   the test. In the branch a > 0, a is 1.0, so t = 1.0 * -0.0 = -0.0 and
   r = 1.0 / t = -inf: r < 0 holds in every execution reaching the
   assertion (IEEE-754, no trap); the program prints r_negative=1 (with
   nd != 0).

   cvalue alone keeps t in {-0., +0.} (computed from a in {-1., 1.}) and
   cannot decide the sign of r; the equality domains re-evaluate t through
   its class {w, t, a * -0.} with a reduced to 1.0, so the assertion is
   proved. */
#include <stdio.h>
volatile int nd = 1;
double w, t, r;
int main(void) {
  double a = nd ? 1.0 : -1.0;
  w = a * -0.0;
  t = a * -0.0;
  if (a > 0) {
    r = 1.0 / t;
    printf("r_negative=%d\n", r < 0);
    /*@ assert neg_inf: r < 0; */
  }
  return 0;
}
