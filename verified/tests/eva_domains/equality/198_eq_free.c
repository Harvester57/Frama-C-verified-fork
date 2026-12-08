/* Issue #198 (EvaGlue_core, bug_eq_free): equality coop_eval returns
   Alarmset.none, erasing cvalue's !\dangling alarm after free().

   Concretely: when nd != 0, p is allocated, q = p records the equality
   {p, q}, and p is freed. Reading q at `int *r = q` is undefined behavior
   (C99 6.2.4p2: indeterminate pointer value).

   Native Eva (-eva-domains cvalue,equality): equality's coop_eval discards
   oracle alarms and returns Alarmset.none, which Domain_product intersects
   with cvalue's !\dangling(&q) alarm, suppressing it completely.
   Verified drop-in (verified-equality with Alarmset.all): preserves cvalue's
   !\dangling(&q) alarm at line 21. */
#include <stdlib.h>
volatile int nd;
int x;
int main(void) {
  int *p = nd ? malloc(sizeof(int)) : &x;
  if (!p) return 0;
  int *q = p;
  if (p != &x) free(p);
  int *r = q;
  int ok = (r == p);
  return ok;
}
