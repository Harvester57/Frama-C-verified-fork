/* Issue #198 (EvaGlue_core, bug_eq_scope): equality coop_eval returns
   Alarmset.none, erasing cvalue's !\dangling alarm after block-scope exit.

   Concretely: when nd != 0, p = &y and q = p record {p, q}; when y's block
   ends, both p and q become indeterminate pointers. Reading q at `int *r = q`
   is undefined behavior (C99 6.2.4p2).

   Native Eva (-eva-domains cvalue,equality): equality's coop_eval returns
   Alarmset.none, erasing cvalue's !\dangling(&q) alarm.
   Verified drop-in (verified-equality with Alarmset.all): preserves cvalue's
   !\dangling(&q) alarm at line 21. */
volatile int nd;
int x;
int main(void) {
  int *p, *q;
  {
    int y = 1;
    p = nd ? &y : &x;
    q = p;
  }
  int *r = q;
  return (r == p);
}
