// DEFECT: bug_classify_invalid_under_hyp
// ROLE: ctrl
// CLASS: bug
// ISSUE: 213
// UB: no
// RUN: frama-c {src} -eva -then -report -then -report-classify -report-exit
// RUN: DIFF_PROBE_MODE=script DIFF_QUERY=P DIFF_PROBE_OUT={work}/dump.json frama-c {src} -eva -then -load-module {probe}
// EXPECT: present \[REVIEW:unclassified.unknown\] main_assert_P
// EXPECT: present consolidated P: CUnknown
// CC_EXPECT: present x=1 P=1
// OBSERVED: same program with an unknown input (Eva Unknown): the property is classified REVIEW
#ifndef __FRAMAC__
#include <stdio.h>
#endif
int main(int c, char **v) {
  int x = c;
  (void)v;
  //@ assert P: x == 1;
#ifndef __FRAMAC__
  printf("x=%d P=%d\n", x, x == 1);
#endif
  return x;
}
