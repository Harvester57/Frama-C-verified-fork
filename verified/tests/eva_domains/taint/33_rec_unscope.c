/* Issue #33 (MemExec_core / Taint_domain): recursion drops caller local taint.

   Run with -eva-unroll-recursive-calls 2 so that rec(1) -> rec(0) is analysed
   as a real recursive call.

   Concretely true: rec(1) stores secret into its local loc, calls rec(0)
   (which has its own loc), then copies its own loc into out. So out == secret
   after rec(1): out depends on secret, and !\tainted(out) is false.
   depth_seen is only ever written with values of n (1 then 0), which do not
   depend on secret: !\tainted(depth_seen) is true.

   Native Eva: Taint_domain ignores the recursion record; the callee's
   "int loc = 0" strongly untaints the shared base loc and leave_scope removes
   it, so out = loc is untainted and !\tainted(out) is proved Valid. */

volatile int v;
int secret;
int out;
int depth_seen;

void rec(int n) {
  int loc = 0;
  depth_seen = n;
  if (n > 0) {
    loc = secret;
    rec(n - 1);
    out = loc;
  }
}

int main(void) {
  secret = v;
  /*@ taint secret; */
  rec(1);
  /*@ check defect: !\tainted(out); */
  /*@ check control: !\tainted(depth_seen); */
  return 0;
}
