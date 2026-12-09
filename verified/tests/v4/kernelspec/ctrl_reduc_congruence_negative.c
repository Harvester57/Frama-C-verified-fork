// DEFECT: bug_reduc_congruence_negative
// ROLE: ctrl
// CLASS: bug
// ISSUE: 226
// UB: no
// RUN: frama-c {src} -eva -reduc -then -wp -wp-prover alt-ergo -wp-timeout 10 -wp-par 1 -wp-prop=P4 -then -report -then -print -no-unicode
// EXPECT: present x % 4 == 1;
// EXPECT: absent \[ Valid \] Check 'P4'
// CC_EXPECT: present y=1 y%4=1
// OBSERVED: non-negative range with the same congruence: the printed predicate is sound and the false check P4 is not proved
#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1;
int main(void) {
  int x = 1, y = 0;
  while (x < 400) {
    y = x;
    x = x + 4;
#ifndef __FRAMAC__
    if (y < 10) printf("y=%d y%%4=%d\n", y, y % 4);
#endif
    //@ check P4: y != 1;
  }
  int r = v;
  int t = 10 / r;
  return t;
}
