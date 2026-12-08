/* Issue #32 (MemExec_core / Octagons, bug_octagons_recursive_finalize_modified):
   Octagons.Domain.finalize_call ignores recursion substitution on post.modified.

   Concretely: rec(1, NULL) sets x = a (1 or 2), y = x + 1, then calls
   rec(0, &x) which writes 10 or 20 to caller's x. Thus x == 10 is reachable
   and reached becomes 1 when v != 0.

   Native Eva (-eva-domains octagon -eva-unroll-recursive-calls 2): post.modified
   records \copy<x> instead of x, so finalize_call keeps stale x - y == -1,
   which contradicts x == 10 and y in {2, 3}, marking reached = 1 Dead and
   proving check(reached == 0) Valid.
   Verified drop-in (verified-octagon): reverts copy bases in post.modified back
   to caller originals before killing pre, leaving reached == 0 Unknown. */
volatile int v;
int reached = 0;

void rec(int n, int *p) {
  if (p != (int *)0) {
    *p = v ? 10 : 20;
    return;
  }
  int a = v ? 1 : 2;
  int x = a;
  int y = x + 1;
  if (n > 0) {
    rec(n - 1, &x);
    if (x == 10) {
      reached = 1;
    }
  }
}

int main(void) {
  rec(1, (int *)0);
  /*@ check reached == 0; */
  return reached;
}
