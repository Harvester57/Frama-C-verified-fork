// DEFECT: bug_reduc_float_bound_inward
// ROLE: bug
// CLASS: bug
// ISSUE: 225
// UB: no
// RUN: frama-c {src} -eva -reduc -reduc-gen-annot all -then -wp -wp-prover alt-ergo -wp-timeout 10 -wp-par 1 -wp-prop=Eva -then -report -then -print -no-unicode
// EXPECT: present big <= 1e\+308;
// EXPECT: present \[ Valid \] Assertion 'Eva,division_by_zero'
// CC_EXPECT: present big=0x1.1ccf385ebc8ap\+1023
// OBSERVED: the bound big <= 1e+308 excludes (double)1e308 = 0x1.1ccf385ebc8ap+1023 > 10^308; the contradictory hypotheses discharge the Eva division_by_zero alarm (a volatile v = 0 divides by zero)
#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1;
int main(void) {
  double big = 1e308;
#ifndef __FRAMAC__
  printf("big=%a\n", big);
#endif
  int r = v;
  int t = 10 / r;
  return t + (big > 0);
}
