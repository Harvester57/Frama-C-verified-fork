/* Control for issue #21: address and element equalities that are still
   true must still be used by the verified domain.

   Concretely: i is 1 or 2 and is not written after p = &a[i] and
   t = a[i]. When t == 30, i is 2, so a[i] is 30 and p is &a[2]: u is 30 and
   r is 1 in every execution reaching the assertions, which hold; the
   program prints u=30 r=1 (with v == 0).

   cvalue alone cannot relate a[i] or p to t (i stays {1, 2}); the equality
   domains do, through the classes {t, a[i]} and {p, q, &a[i]}. */
#include <stdio.h>
volatile int v;
int main(void) {
  int a[4] = {10, 20, 30, 40};
  int i = v ? 1 : 2;
  int *p = &a[i];
  int t = a[i];
  if (t == 30) {
    int u = a[i];
    /*@ assert u == 30; */
    int *q = &a[i];
    int r = (q == p);
    /*@ assert r == 1; */
    printf("u=%d r=%d\n", u, r);
  }
  return 0;
}
