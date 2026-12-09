// DEFECT: bug_reduc_float_bound_inward
// ROLE: ctrl
// CLASS: bug
// ISSUE: 225
// UB: no
// RUN: frama-c {src} -eva -then -wp -wp-prover alt-ergo -wp-prop B1 -wp-timeout 10 -wp-par 1 -then -report
// EXPECT: absent \[ Valid \] Check 'B1'
// CC_EXPECT: present B1=0
// OBSERVED: without -reduc the check B1 is not proved
#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1;
int main(void) {
  double x = v ? 1.0 / 3.0 : 0.25;
#ifndef __FRAMAC__
  printf("x=%a (x<=0.333333333333)=%d B1=%d\n", x, x <= 0.333333333333, x < 0.3333333333332);
#endif
  //@ check B1: x < 0.3333333333332;
  int r = v;
  int t = 10 / r;
  return t;
}
