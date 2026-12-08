/* Issue #117 (Hcexprs, bug_hcexprs_signed_zero): Hcexprs hash-conses
   a * -0. and a * -(-0.) to one expression, because Eva_ast equality
   compares floating-point constants with OCaml's float = (0. = -0.).

   Concretely: a is 1.0 or -1.0; in the branch a > 0, a is 1.0, so
   t = a * -(-0.0) = 1.0 * +0.0 = +0.0 and r = 1.0 / t = +inf: r > 0 holds
   in every execution reaching the assertion (IEEE-754, no trap); the
   program prints r_positive=1 (with nd != 0).

   Native Eva (-eva-domains equality -warn-special-float none): t is put in
   the class of w = a * -0. (const_fold gives the constants -0. and +0.,
   equal for HCE), t is evaluated through a * -0. = -0., r as -inf, and the
   true assertion gets status invalid. */
#include <stdio.h>
volatile int nd = 1;
double w, t, r;
int main(void) {
  double a = nd ? 1.0 : -1.0;
  w = a * -0.0;
  t = a * -(-0.0);
  if (a > 0) {
    r = 1.0 / t;
    printf("r_positive=%d\n", r > 0);
    /*@ assert pos_inf: r > 0; */
  }
  return 0;
}
