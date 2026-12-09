// DEFECT: bug_ghost_nonterm_call
// ROLE: bug
// CLASS: bug
// ISSUE: 223
// UB: yes
// RUN: frama-c {src} -machdep gcc_x86_64 -eva -then -report
// EXPECT: absent invalid user input
// EXPECT: present NON TERMINATING FUNCTION
// EXPECT: present \[ Dead \] Assertion 'NZ'
// EXPECT: absent division_by_zero
// CC_EXPECT: present SIGNAL 8
// OBSERVED: a call to a non-terminating ghost function is accepted; Eva treats the rest of main as dead (no division alarm, NZ Dead) while the ghost-erased binary divides by zero
#ifndef __FRAMAC__
#include <stdio.h>
#endif
int x = 0;
/*@ ghost void spin(void) { while (1); } */
int main(void) {
  /*@ ghost spin(); */
  //@ assert NZ: x != 0;
  int z = 100 / x;
#ifndef __FRAMAC__
  fprintf(stderr, "z=%d\n", z);
#endif
  return z;
}
