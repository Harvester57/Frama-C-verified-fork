/* Issue #33 family, recursion and argument binding (Taint_domain ignores
   the recursion record): taint carried by the arguments of a recursive call.

   Run with -eva-unroll-recursive-calls 3. In a recursive call the formals
   of the callee are the same variables as the caller's formals; Eva renames
   the caller's variables passed directly as arguments (substitution) and
   leaves the others in place (withdrawal).

   Concretely true:
   - pass(1, secret) calls pass(0, s) and stores s, i.e. secret, into out1:
     !\tainted(out1) is false.
   - swap(1, secret, 0) calls swap(0, 0, secret) and stores b, i.e. secret,
     into out2: !\tainted(out2) is false.
   - swap_expr(1, secret, 0) calls swap_expr(0, 0 + 0, secret + 0) and stores
     b, i.e. secret, into out3: !\tainted(out3) is false.
   - every frame stores n into depth, never a value of secret:
     !\tainted(depth) is true. */

volatile int v;
int secret, out1, out2, out3, depth;

void pass(int n, int s) {
  depth = n;
  if (n > 0) pass(n - 1, s);
  else out1 = s;
}

void swap(int n, int a, int b) {
  if (n > 0) swap(n - 1, b, a);
  else out2 = b;
}

void swap_expr(int n, int a, int b) {
  if (n > 0) swap_expr(n - 1, b + 0, a + 0);
  else out3 = b;
}

int main(void) {
  secret = v;
  /*@ taint secret; */
  pass(1, secret);
  swap(1, secret, 0);
  swap_expr(1, secret, 0);
  /*@ check pass: !\tainted(out1); */
  /*@ check swap: !\tainted(out2); */
  /*@ check swap_expr: !\tainted(out3); */
  /*@ check control: !\tainted(depth); */
  return 0;
}
