/* Control for issue #9: non-aliasing indexed self-increment.

   Concretely: i is 1 or 2 and never aliased with a[1..2], so after
   a[i] = a[i] + 1, a[i] - z == 1 holds in every execution.

   cvalue alone loses the relation between a[i] and z (diff in [-1..3]);
   both native octagon and verified-octagon prove diff == 1 Valid. */
#include <__fc_builtin.h>
int main(void) {
  int a[4] = {1, 2, 3, 4};
  int i = Frama_C_interval(1, 2);
  int z = a[i];
  a[i] = a[i] + 1;
  int diff = a[i] - z;
  /*@ check diff == 1; */
  return diff;
}
