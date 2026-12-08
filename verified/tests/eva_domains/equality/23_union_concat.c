/* Issue #23 (Equality_core, bug_union_partition_corrupt): attempt to reach
   Equality.Set.union (equality.ml:320-330) in a whole-program analysis.

   The native union is reached by finalize_call (concat of the caller's
   classes with the callee's, -eva-equality-through-calls formals or none)
   and by narrow. This program builds, in the shape of the deterministic
   reproducer of equality-verified/diff/diff_probe.ml (Part D), the caller
   classes {g2, g3} and {g0, g4, g2 + g3, g3 + g4} and the callee classes
   {g3, g4} and {g2 + g3, g0 + g1}, which concat must merge into one class.

   Concretely: with v == 0 every g is 0, every test is false, and the
   assertion w == 0 holds in every execution reaching it (when g3 == 0,
   g4 == g3 by the merged class); the program returns 0.

   Observed on Frama-C 34.0~beta: the native union merges the classes
   correctly here (the hash-consing order of the program's terms does not
   hit the corrupting iteration order), so the defect is not reproduced in
   whole-program Eva; both domains prove the assertion. */
volatile int v;
int g0, g1, g2, g3, g4;
void callee(void) {
  if (g3 != g4) while (1) {}
  if (g0 + g1 != g2 + g3) while (1) {}
}
int main(void) {
  g2 = v;
  g3 = g2;
  g0 = v;
  g4 = g0;
  g1 = v;
  if (g0 != g2 + g3) while (1) {}
  if (g0 != g3 + g4) while (1) {}
  callee();
  if (g3 == 0) {
    int w = g4;
    /*@ assert w == 0; */
  }
  return 0;
}
