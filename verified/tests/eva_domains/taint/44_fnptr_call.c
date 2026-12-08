/* Issue #44 (Taint_core): start_call ignores a tainted function-pointer
   callee.

   Concretely true: fp is f1 when secret != 0 and f2 otherwise, so the call
   fp() stores 1 or 2 into out depending on secret: !\tainted(out) is false.
   gp always points to f3, which stores 3 into out2: out2 does not depend on
   secret and !\tainted(out2) is true.

   Native Eva: the callee runs with tainted_call = false because start_call
   only looks at enclosing tainted tests, so the constant stores into out are
   untainted and !\tainted(out) is proved Valid. */

volatile int v;
int secret, out, out2;
void (*fp)(void);
void (*gp)(void);

void f1(void) { out = 1; }
void f2(void) { out = 2; }
void f3(void) { out2 = 3; }

int main(void) {
  secret = v;
  /*@ taint secret; */
  fp = secret ? f1 : f2;
  gp = f3;
  out = 0;
  gp();
  fp();
  /*@ check defect: !\tainted(out); */
  /*@ check control: !\tainted(out2); */
  return 0;
}
