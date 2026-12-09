// DEFECT: bug_ghost_builtin_write
// ROLE: ctrl
// CLASS: bug
// ISSUE: 222
// UB: no
// RUN: frama-c {src} -machdep gcc_x86_64 -wp -wp-rte -wp-prover alt-ergo,z3 -wp-timeout 20 -wp-par 1 -wp-fct main -then -report
// EXPECT: present \[ Valid \] Assertion 'X1'
// EXPECT: present \[ Valid \] Assertion 'rte,division_by_zero'
// CC_EXPECT: present x=1 z=100
// OBSERVED: the same call as real (non-ghost) code: the proofs are right, the binary prints x=1 z=100
#ifndef __FRAMAC__
#include <stdio.h>
#endif
/*@ requires \valid((char *)s);
    requires n == 1;
    assigns *((char *)s) \from c;
    assigns \result \from s;
    ensures *((char *)s) == (char)c;
    ensures \result == s;
*/
void *__builtin_memset(void *s, int c, unsigned long n);

char x = 0;
int main(void) {
  __builtin_memset(&x, 1, 1);
  //@ assert X1: x == 1;
  int z = 100 / x;
#ifndef __FRAMAC__
  printf("x=%d z=%d\n", x, z);
#endif
  return z == 100 ? 0 : 1;
}
