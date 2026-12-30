/* Genuine C99 workload exercising Equality_core_rocq.z_is_included and
   Equality_core_rocq.api_eqd_is_included_hc via verified-equality's fixpoint
   inclusion check (Internal.is_included -> eqs_inc && mod_inc) on a loop with
   conditionally modified variables and preserved equalities.
*/

volatile int nondet;

int main(void) {
  int x = 0, y = 0, z = 0, w = 0, i = 0;
  while (i < 10) {
    x = i;
    y = x;
    if (nondet) {
      z = i;
      w = z;
    }
    if (nondet) {
      i++;
    }
  }
  return y + w;
}
