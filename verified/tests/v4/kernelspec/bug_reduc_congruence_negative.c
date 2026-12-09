// DEFECT: bug_reduc_congruence_negative
// ROLE: bug
// CLASS: bug
// ISSUE: 226
// UB: no
// RUN: frama-c {src} -eva -reduc -then -wp -wp-prover alt-ergo -wp-timeout 10 -wp-par 1 -wp-prop=I1 -then -report -then -print -no-unicode
// EXPECT: present x % 4 == 1;
// EXPECT: present \[ Valid \] Check 'I1'
// CC_EXPECT: present y=-399 y%4=-3
// OBSERVED: Eva's floor congruence (rem 1 mod 4) is printed with the truncating ACSL %: x % 4 == 1 excludes -399; WP proves the false check I1
#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1;
int main(void) {
  int x = -399, y = 0;
  while (x < 400) {
    y = x;
    x = x + 4;
#ifndef __FRAMAC__
    if (y < -390) printf("y=%d y%%4=%d\n", y, y % 4);
#endif
    //@ check I1: y != -399;
  }
  int r = v;
  int t = 10 / r;
  return t;
}
