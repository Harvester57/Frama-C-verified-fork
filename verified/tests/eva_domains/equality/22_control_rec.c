/* Control for issue #22: an equality that a recursive computation does not
   invalidate must survive it in the verified domain.

   Concretely: main sets g1 to 1 or 2 and g2 = g1, then calls the recursive
   function f(1, &g3), whose frames only write their own locals and g3.
   Back in main g1 == g2 still holds, so when g1 == 1, w = g2 is 1: the
   assertion holds in every execution reaching it; the program prints w=1
   (with v != 0) or nothing (v == 0).

   cvalue alone cannot relate g2 to g1 (both stay {1, 2}); the equality
   domains do, through the class {g1, g2} restored by finalize_call after
   the recursive calls (scope exits of the recursive frames do not touch
   it). */
#include <stdio.h>
volatile int v;
int g1, g2, g3;
void f(int n, int *p) {
  int x = n;
  int y = x;
  if (n > 0) {
    f(n - 1, &x);
    *p = x + y;
  } else {
    *p = 99;
  }
}
int main(void) {
  g1 = v ? 1 : 2;
  g2 = g1;
  f(1, &g3);
  if (g1 == 1) {
    int w = g2;
    /*@ assert w == 1; */
    printf("w=%d\n", w);
  }
  return 0;
}
