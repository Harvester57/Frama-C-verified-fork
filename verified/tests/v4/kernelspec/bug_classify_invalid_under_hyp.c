// DEFECT: bug_classify_invalid_under_hyp
// ROLE: bug
// CLASS: bug
// ISSUE: 213
// UB: no
// RUN: frama-c {src} -eva -then -report -then -report-classify -report-exit
// RUN: DIFF_PROBE_MODE=script DIFF_QUERY=P DIFF_PROBE_OUT={work}/dump.json frama-c {src} -eva -then -load-module {probe}
// EXPECT: present got status invalid
// EXPECT: present \[ Alarm \] Assertion 'P'
// EXPECT: present \[report\] Classification
// EXPECT: absent main_assert_P
// EXPECT: present consolidated P: CInvalidUnderHyp
// CC_EXPECT: present x=5 P=0
// OBSERVED: Eva proves P invalid (Invalid_under_hyp: untried reachability); -report-classify lists nothing (no ERROR, no REVIEW) and exits 0, while gcc reaches P with x == 5
#ifndef __FRAMAC__
#include <stdio.h>
#endif
int main(void) {
  int x = 5;
  //@ assert P: x == 1;
#ifndef __FRAMAC__
  printf("x=%d P=%d\n", x, x == 1);
#endif
  return x;
}
