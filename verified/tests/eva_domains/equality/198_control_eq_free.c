/* Control for issue #198 (free): all pointer reads happen before free().

   Concretely: q = p and r = q all execute while p is valid (either &x or a
   live malloc block), so when r == &x, p == &x holds in every execution with
   zero dangling-pointer alarms.

   cvalue alone leaves ok == 1 Unknown because reducing r to &x does not
   narrow p ({&x; &__malloc_...}); verified-equality propagates the reduction
   through {p, q, r} and proves ok == 1 Valid with zero dangling alarms. */
#include <stdlib.h>
volatile int nd;
int x;
int main(void) {
  int *p = nd ? malloc(sizeof(int)) : &x;
  if (!p) return 0;
  int *q = p;
  int *r = q;
  int ok = 0;
  if (r == &x) {
    ok = (p == &x);
    /*@ assert ok == 1; */
  }
  if (p != &x) free(p);
  return ok;
}
