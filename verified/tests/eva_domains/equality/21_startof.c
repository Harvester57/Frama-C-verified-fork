/* Issue #21 (Equality_core, bug_stale_addrof_kill): stale StartOf equality
   (array decay of m[i]) after a write to the index.

   Concretely: i is 0 or 1, p = m[i] (address of row i), then i is
   incremented, so q = m[i] is the next row and p != q: eq is 0 in every
   execution and the assertion holds; the program prints eq=0.

   Native Eva (-eva-domains equality): the class {p, m[i]} survives the
   write to i, q is evaluated as the stale p, and the analysis reaches
   bottom without alarm. */
#include <stdio.h>
volatile int v;
int main(void) {
  int m[3][2] = {{1, 2}, {3, 4}, {5, 6}};
  int i = v ? 0 : 1;
  int *p = m[i];
  i = i + 1;
  int *q = m[i];
  int eq = (p == q);
  /*@ assert eq == 0; */
  printf("eq=%d\n", eq);
  return eq;
}
