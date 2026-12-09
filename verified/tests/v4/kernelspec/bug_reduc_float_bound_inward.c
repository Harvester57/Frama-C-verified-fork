// DEFECT: bug_reduc_float_bound_inward
// ROLE: bug
// CLASS: bug
// ISSUE: 225
// UB: no
// RUN: frama-c {src} -eva -reduc -reduc-gen-annot all -then -wp -wp-prover alt-ergo -wp-prop B1 -wp-timeout 10 -wp-par 1 -then -report -then -print -no-unicode
// EXPECT: present x <= 0.333333333333;
// EXPECT: present \[ Valid \] Check 'B1'
// CC_EXPECT: present \(x<=0.333333333333\)=0
// CC_EXPECT: present B1=0
// OBSERVED: the reduc bound x <= 0.333333333333 (%.12g) excludes x = 1.0/3.0; WP proves the false check B1 from it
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
