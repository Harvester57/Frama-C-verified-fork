/* Issue #21 (Equality_core, bug_stale_addrof_kill): stale AddrOf equality
   after a write to the index.

   Concretely: i is 0 or 1, p = &a[i], then i is incremented, so q = &a[i]
   is the next element and p != q: eq is 0 in every execution and the
   assertion holds; the program prints eq=0.

   Native Eva (-eva-domains equality): the class {p, &a[i]} survives the
   write to i (equality.ml:248-252, hcexprs.ml:136-137 only kill AddrOf
   terms on Deleted kills), q is evaluated as the stale p, and the analysis
   reaches bottom without alarm (the assertion is never evaluated). */
#include <stdio.h>
volatile int v;
int main(void) {
  int a[4] = {10, 20, 30, 40};
  int i = v ? 0 : 1;
  int *p = &a[i];
  i = i + 1;
  int *q = &a[i];
  int eq = (p == q);
  /*@ assert eq == 0; */
  printf("eq=%d\n", eq);
  return eq;
}
