/* Issue #9 (Octagons_core, bug_octagon_self_indirect_sub_delta):
   assign_variable runs sub_delta before checking data/indirect intersection.

   Concretely: when a[0] == 0 initially, z = a[0] = 0; a[a[0]] = a[a[0]] + 1
   writes a[0] = 1, so after = a[a[0]] reads a[1] = 2 and diff = 2 != 1.

   Native Eva (-eva-domains octagon): shifts a[a[0]] - z by +1 before checking
   self-indirect intersection, proving check(diff == 1) Valid with 0 alarms.
   Verified drop-in (verified-octagon): checks data/indirect intersection first
   and forgets a[a[0]] via api_oct_assign_unknown, leaving diff == 1 Unknown. */
#include <__fc_builtin.h>
int main(void) {
  int a[4] = {0, 2, 0, 0};
  if (Frama_C_interval(0, 1)) a[0] = 1;
  int z = a[a[0]];
  a[a[0]] = a[a[0]] + 1;
  int after = a[a[0]];
  int diff = after - z;
  /*@ check diff == 1; */
  return diff;
}
