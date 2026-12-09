// DEFECT: bug_false_reachable_dead
// ROLE: ctrl
// CLASS: bug
// ISSUE: 215
// UB: no
// RUN: DIFF_PROBE_MODE=script DIFF_EMITS=1:pP:T:;2:pP:FAR: DIFF_QUERY=pP DIFF_PROBE_OUT={work}/dump.json frama-c {src} -load-module {probe} -then -report
// EXPECT: present consolidated pP: CInconsistent
// EXPECT: present \[ Unsound \] Assertion 'pP'
// CC_EXPECT: present pP=0
// OBSERVED: both emitters hypothesis-free: the conflict is reported Inconsistent (Unsound)
#ifndef __FRAMAC__
#include <stdio.h>
#endif
void f(int x) {
  //@ assert pP: x > 2;
#ifndef __FRAMAC__
  printf("pP=%d\n", x > 2);
#endif
}

#ifndef __FRAMAC__
int main(void) {
  f(1);
  return 0;
}
#endif
