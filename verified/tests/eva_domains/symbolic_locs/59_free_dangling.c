/* Issue 59 (SymbolicLocs_core, bug_free_dangling).
   Concretely true: when nd == 0 the program is defined and prints ok=1;
   when nd != 0, p is freed and the read of t[i] at the line marked READ
   reads a dangling pointer (undefined behaviour). A sound analysis must
   therefore emit the alarm !\dangling(&t[i]) on that line, as the
   cvalue-only analysis does. This reproducer is deliberately not UB-free:
   the defect is a missing alarm, and only an execution with undefined
   behaviour can make that alarm a true one.
   Native Eva (-eva-domains symbolic-locations): no transfer function
   handles free, the key t[i] -> {&__malloc_main_l...} survives, answers the
   read with Alarmset.none, and the dangling alarm disappears. */
#include <stdio.h>
#include <stdlib.h>
volatile int nd;
int *t[2];
int i;
int main(void) {
  i = nd ? 0 : 1;
  int *p = malloc(sizeof(int));
  if (!p) return 0;
  *p = 3;
  t[0] = 0; t[1] = 0;
  t[i] = p;
  if (nd) free(p);
  int *r = t[i]; /* READ */
  int ok = (r == p);
  printf("ok=%d\n", ok);
  /*@ assert reach: \true; */
  return 0;
}
