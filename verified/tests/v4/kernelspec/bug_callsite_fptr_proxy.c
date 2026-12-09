// DEFECT: bug_callsite_fptr_proxy
// ROLE: bug
// CLASS: bug
// ISSUE: 214
// UB: no
// RUN: frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -report
// EXPECT: present \[ Valid \] Pre-condition 'Pos'
// CC_EXPECT: present f entered with x=-1
// OBSERVED: the precondition proxy only conjoins direct call sites: Pos is Valid although fp(-1) enters f with x == -1 (gcc/clang)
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
  b = fp(-1);
  return a + b;
}
