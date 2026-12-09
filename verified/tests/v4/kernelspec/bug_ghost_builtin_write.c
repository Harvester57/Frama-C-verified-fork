// DEFECT: bug_ghost_builtin_write
// ROLE: bug
// CLASS: bug
// ISSUE: 222
// UB: yes
// RUN: frama-c {src} -machdep gcc_x86_64 -wp -wp-rte -wp-prover alt-ergo,z3 -wp-timeout 20 -wp-par 1 -wp-fct main -then -report
// EXPECT: absent invalid user input
// EXPECT: absent ghost:bad-use
// EXPECT: present \[ Valid \] Assertion 'X1'
// EXPECT: present \[ Valid \] Assertion 'rte,division_by_zero'
// CC_EXPECT: present SIGNAL 8
// OBSERVED: the ghost checker accepts a builtin call writing the non-ghost x from ghost code; WP proves x == 1 and the division safe, while the compiled (ghost-erased) program divides by zero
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
  /*@ ghost __builtin_memset(&x, 1, 1); */
  //@ assert X1: x == 1;
  int z = 100 / x;
#ifndef __FRAMAC__
  printf("x=%d z=%d\n", x, z);
#endif
  return z == 100 ? 0 : 1;
}
