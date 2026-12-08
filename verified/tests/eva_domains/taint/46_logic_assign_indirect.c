/* Issue #46 (Taint_core): logic_assign records an indirect (control)
   \from dependency as direct taint only.

   Concretely true: mid is 1 when secret != 0 and 0 otherwise, through a
   control dependency only; spec_copy may be "out = mid;", so out depends on
   secret through control flow: !\tainted_indirectly(out) is false.
   No data flows from secret to mid or out: !\tainted_directly(out) is true.

   Native Eva: logic_assign sees mid tainted (control) and joins out into the
   data zone only, so !\tainted_indirectly(out) is proved Valid. */

volatile int v;
int secret, mid, out;

/*@ assigns out \from mid; */
void spec_copy(void);

int main(void) {
  secret = v;
  /*@ taint secret; */
  mid = 0;
  if (secret) mid = 1;
  spec_copy();
  /*@ check defect: !\tainted_indirectly(out); */
  /*@ check control: !\tainted_directly(out); */
  return 0;
}
