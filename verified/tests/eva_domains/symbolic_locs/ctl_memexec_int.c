/* Control for issues 57 and 58 (Mem_exec replay).
   Concretely true: f only writes x through g and never touches t or i, so
   after the weak update t[i] = 5 and two calls to f, t[i] still holds 5.
   The cvalue domain alone only knows t[i] in {0; 5}; the assertion needs
   the symbolic location t[i] -> {5}, which survives the Mem_exec replay of
   the second call (its zone, t and i, is not touched by f). Both the
   native and the verified domains prove it. */
volatile int nd;
int t[2];
int *g;
int i;
void f(void) { *g = 1; }
int main(void) {
  int x = 0;
  i = nd ? 0 : 1;
  g = &x;
  t[0] = 0; t[1] = 0;
  t[i] = 5;
  f();
  f();
  int r = t[i];
  /*@ assert kept_r: r == 5; */
  return r;
}
