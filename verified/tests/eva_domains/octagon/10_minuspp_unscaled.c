/* Issue #10 (Octagons_core, bug_octagon_minuspp_unscaled):
   Rewriting.make_octagons drops sizeof(*e1) when recording MinusPP.

   Concretely: when i == 5 and j == 4, p - q == 1 holds and reached becomes 1.

   Native Eva (-eva-domains octagon): records p - q in {1} byte instead of {4}
   bytes, conflicting with 4*i and 4*j and marking reached = 1 Dead (proving
   check(reached == 0) Valid with 0 alarms).
   Verified drop-in (verified-octagon): scales MinusPP by sizeof(int) = 4,
   keeping reached == 1 reachable and check(reached == 0) Unknown. */
#include <__fc_builtin.h>
int main(void) {
  int i = Frama_C_interval(1, 10);
  int j = Frama_C_interval(1, 10);
  int *p = (int *)0 + i;
  int *q = (int *)0 + j;
  int reached = 0;
  if (p - q == 1) {
    if (i == 5) {
      reached = 1;
    }
  }
  /*@ check reached == 0; */
  return reached;
}
