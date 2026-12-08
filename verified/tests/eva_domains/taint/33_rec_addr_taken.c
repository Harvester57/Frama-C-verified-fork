/* Issue #33, address-taken variant (Taint_domain ignores the recursion
   record): taint written by a deeper recursive frame into a caller's local
   through a pointer is lost.

   Run with -eva-unroll-recursive-calls 3. Eva renames the caller's
   address-taken local loc to a copy for the duration of the recursive call
   (Eval.recursion.substitution); the native taint domain ignores the
   renaming.

   Concretely true: rec_leak(2, &out2) -> rec_leak(1, &loc) ->
   rec_leak(0, &loc'), which stores secret2 into loc'; each frame then copies
   its loc into *q, so out2 == secret2: !\tainted(out2) is false.
   rec_addr only ever stores values of n: !\tainted(out) is true.

   Native Eva: the write of the deepest frame goes to the renamed copy of loc,
   and the taint never comes back to the caller's loc: !\tainted(out2) is
   proved Valid. */

volatile int v;
int out, out2, secret2;

void rec_addr(int n, int *q) {
  int loc = n;
  if (n > 0) rec_addr(n - 1, &loc);
  *q = loc;
}

void rec_leak(int n, int *q) {
  int loc = 0;
  if (n > 0) {
    rec_leak(n - 1, &loc);
    *q = loc;
  } else {
    *q = secret2;
  }
}

int main(void) {
  secret2 = v;
  /*@ taint secret2; */
  rec_addr(2, &out);
  rec_leak(2, &out2);
  /*@ check defect: !\tainted(out2); */
  /*@ check control: !\tainted(out); */
  return 0;
}
