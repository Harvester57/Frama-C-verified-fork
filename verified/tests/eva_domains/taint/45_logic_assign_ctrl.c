/* Issue #45, first witness (Taint_core): logic_assign ignores the tainted
   control scope of a call to a specification-only function.

   Concretely true: for any implementation of spec_fn satisfying its
   contract (e.g. "out = clean + 1;"), out is modified only when secret != 0,
   so out = 0 or out = 2 depending on secret: !\tainted(out) is false.
   spec_clean is called unconditionally with an untainted dependency:
   !\tainted(out2) is true.

   Native Eva: logic_assign only tests whether the \from dependencies are
   tainted (clean is not) and ignores the enclosing tainted test:
   !\tainted(out) is proved Valid. */

volatile int v;
int secret, clean, out, out2;

/*@ assigns out \from clean; */
void spec_fn(void);

/*@ assigns out2 \from clean; */
void spec_clean(void);

int main(void) {
  secret = v;
  /*@ taint secret; */
  clean = 1;
  out = 0;
  spec_clean();
  if (secret) {
    spec_fn();
  }
  /*@ check defect: !\tainted(out); */
  /*@ check control: !\tainted(out2); */
  return 0;
}
