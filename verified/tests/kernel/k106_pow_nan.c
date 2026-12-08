/* Issue #106 (BuiltinsFloat_core): Float_interval.pow returns NaN only for
   pow(NaN, y) with y containing 0, dropping the C99 Annex F result 1
   (pow(x, +/-0) = 1 for any x, even NaN).

   Run with -warn-special-float none. Concretely true: y = 0.0 is a possible
   value of Frama_C_double_interval(0.0, 1.0), and pow(NAN, 0.0) == 1.0, so
   the branch is reachable and its assertion holds: it must not be reported
   dead (or invalid). */
#include <math.h>
#include "__fc_builtin.h"

int main(void)
{
  double x = NAN;
  double y = Frama_C_double_interval(0.0, 1.0);
  double r = pow(x, y);
  int reached = 0;
  if (r == 1.0) {
    /*@ assert r == 1.0; */
    reached = 1;
  }
  /*@ assert reached == 0 || reached == 1; */
  return reached;
}
