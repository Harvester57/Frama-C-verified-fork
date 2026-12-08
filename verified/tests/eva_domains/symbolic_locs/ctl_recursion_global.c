/* Control for issues 60 and 61 (recursive calls).
   Concretely true: rec never writes t or i, so after the weak update
   t[i] = 5 and the recursive calls rec(1) -> rec(0), t[i] still holds 5,
   and inside rec(0) the caller-independent key t[i] is still 5.
   The cvalue domain alone only knows t[i] in {0; 5}; both assertions need
   the symbolic location t[i] -> {5}, which does not depend on the bases
   substituted at the recursive call. Both domains prove them. */
volatile int nd;
int t[2];
int i;
int res;
void rec(int n) {
  int x;
  x = n;
  if (n == 0) {
    res = t[i];
    /*@ assert inner: res == 5; */
    return;
  }
  rec(x - 1);
}
int main(void) {
  i = nd ? 0 : 1;
  t[0] = 0; t[1] = 0;
  t[i] = 5;
  rec(1);
  int r = t[i];
  /*@ assert outer: r == 5; */
  return r;
}
