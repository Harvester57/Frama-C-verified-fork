/* Genuine C99 workload exercising Equality_core_rocq.z_is_included via
   verified-equality's fixpoint inclusion check (Internal.is_included ->
   eqs_inc && mod_inc) inside a callee whose loop expands eds_modified from
   {k, g1} to {k, g1, g2} on iteration 2 via `g2 = g3` (zero CIL temporary,
   identical Cvalue {10; 20}, and empty eds_eqs after branch join).
   Negating z_is_included terminates the loop prematurely with post.eds_modified
   = {k, g1}, so finalize_call fails to invalidate snap == g2 in main and
   reduce_further on (g2 == 10) narrows the return value from {0; 10; 20} to {0; 10}.
*/

volatile int nondet;
int g1 = 0;
int g2 = 0;
int g3 = 0;

void helper(void) {
  int k = 0;
  while (nondet) {
    if (k == 0) {
      g1 = 1;
      k = 1;
    } else {
      g2 = g3;
    }
  }
}

int main(void) {
  g2 = nondet ? 10 : 20;
  g3 = nondet ? 10 : 20;
  int snap = g2;
  helper();
  if (g2 == 10) {
    return snap;
  }
  return 0;
}
