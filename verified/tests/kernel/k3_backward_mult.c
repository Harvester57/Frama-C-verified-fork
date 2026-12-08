/* Issue #3 (Ival_core): Ival.backward_mult_int_left passes Z.one instead of
   Z.minus_one to backward_mult_neg_left and drops the negative solutions of
   x * y in [1..100] when y straddles 0.

   Concretely true: x = -1, y = -1 is a possible execution (both values are
   in the Frama_C_interval ranges), x * y = 1 > 0, so the branch is taken with
   x = -1: the assertion "x >= 0" is FALSE in that execution, hence it must
   not be proven valid. The second assertion holds in every execution. */
#include "__fc_builtin.h"

int main(void)
{
  int x = Frama_C_interval(-10, 10);
  int y = Frama_C_interval(-10, 10);
  int r = 0;
  if (x * y > 0) {
    /*@ assert x >= 0; */
    r = 1;
  }
  /*@ assert -10 <= x <= 10; */
  return r;
}
