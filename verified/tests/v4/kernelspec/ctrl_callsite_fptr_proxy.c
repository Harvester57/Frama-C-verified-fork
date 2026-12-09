// DEFECT: bug_callsite_fptr_proxy
// ROLE: ctrl
// CLASS: bug
// ISSUE: 214
// UB: no
// RUN: frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -report
// EXPECT: present \[ - \] Pre-condition 'Pos'
// EXPECT: absent \[ Valid \] Pre-condition 'Pos'
// CC_EXPECT: present f entered with x=-1
// OBSERVED: with a calls clause the indirect call site is a proxy instance and Pos stays unproved
#ifndef __FRAMAC__
#include <stdio.h>
#endif
/*@ requires Pos: x > 0;
    assigns \nothing; */
int f(int x) {
#ifndef __FRAMAC__
  printf("f entered with x=%d\n", x);
#endif
  return x;
}

int main(void) {
  int (*fp)(int) = &f;
  int a = f(1);
  int b;
  //@ calls f;
  b = fp(-1);
  return a + b;
}
