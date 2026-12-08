/* Issue #34 (MemExec_core / Mem_exec + Taint_domain.filter): a Mem_exec cache
   hit drops the ACSL taint that the callee adds to a base outside its C
   outputs.

   Concretely true (taint semantics of the ACSL annotation): every call to f
   executes "taint g", so after each call g is tainted, and !\tainted(g) is
   false after both calls.

   Native Eva: f's C outputs are {x}; Mem_exec stores f's output state
   filtered on its input/output bases, which drops g. The second call reuses
   the cached result and g is reported untainted: !\tainted(g) is proved
   Valid after the second call (Unknown after the first one, and Unknown with
   -eva-no-memexec). */

volatile int v;
int g, h, x;

void f(void) {
  /*@ taint g; */
  x = 1;
}

int main(void) {
  h = v;
  /*@ taint h; */
  g = v;
  f();
  /*@ check call1: !\tainted(g); */
  g = 0;
  g = v;
  f();
  /*@ check defect: !\tainted(g); */
  /*@ check control: !\tainted(x); */
  return 0;
}
