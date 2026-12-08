/* Issue #43 (Taint_core): LatticeSingleTaint.is_included ignores
   assume_stmts and tainted_call, so the loop fixpoint stops before the
   control dependency on "if (secret) break;" reaches the loop body.

   Concretely true: with the same input stream for v, whether the loop runs
   another iteration (and executes out = 1) depends on secret. E.g. with
   v = 0 (first read), then 1, 0, 1, 1, 0: secret = 1 exits after the first
   iteration with out == 0, secret = 0 keeps iterating and exits with
   out == 1. So out depends on secret and !\tainted(out) is false.
   after is written once after the loop with a constant: !\tainted(after) is
   true (the statement postdominates the tainted test).

   Native Eva: the second iteration's state differs from the first only by
   assume_stmts, which is_included ignores; the fixpoint is declared reached
   and out = 1 is never seen under the tainted test: !\tainted(out) is proved
   Valid. */

volatile int v;
int secret, out, after;

int main(void) {
  secret = v;
  /*@ taint secret; */
  out = v ? 0 : 1;
  while (v) {
    if (v) {
      out = 1;
    }
    if (secret) {
      break;
    }
  }
  after = 2;
  /*@ check defect: !\tainted(out); */
  /*@ check control: !\tainted(after); */
  return 0;
}
