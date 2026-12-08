/* Issue #21 (Equality_core, bug_stale_addrof_kill): stale AddrOf equality
   on a field address after a write to the pointer.

   Concretely: ptr points to s1 or s2, p = &ptr->y, then ptr = &s3, so
   q = &s3.y differs from p: eq is 0 in every execution and the assertion
   holds; the program prints eq=0.

   Native Eva (-eva-domains equality): the class {p, &ptr->y} survives the
   write to ptr, q is evaluated as the stale p, and the analysis reaches
   bottom without alarm. */
#include <stdio.h>
struct S { int x; int y; };
volatile int v;
int main(void) {
  struct S s1 = {1, 2}, s2 = {3, 4}, s3 = {5, 6};
  struct S *ptr = v ? &s1 : &s2;
  int *p = &ptr->y;
  ptr = &s3;
  int *q = &ptr->y;
  int eq = (p == q);
  /*@ assert eq == 0; */
  printf("eq=%d\n", eq);
  return eq;
}
