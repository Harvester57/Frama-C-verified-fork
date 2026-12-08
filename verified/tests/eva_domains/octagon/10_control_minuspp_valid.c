/* Control for issue #10: valid relational pointer ordering.

   Concretely: p = a + i and q = p + 1 inside a[16], so p < q holds in every
   execution.

   cvalue alone loses the offset correlation between p and q (both span
   a[0..10]); both native octagon and verified-octagon prove p < q Valid. */
#include <__fc_builtin.h>
int main(void) {
  int a[16];
  int i = Frama_C_interval(0, 10);
  int *p = a + i;
  int *q = p + 1;
  int lt = (p < q);
  /*@ check lt == 1; */
  return lt;
}
