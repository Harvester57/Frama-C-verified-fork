// DEFECT: bug_false_reachable_dead
// ROLE: bug
// CLASS: bug
// ISSUE: 215
// UB: no
// RUN: DIFF_PROBE_MODE=script DIFF_EMITS=1:pQ:T:;2:pQ:FAR:;1:pP:T:pU;2:pP:FAR:;1:pU:DK: DIFF_QUERY=pP,pQ,pU DIFF_PROBE_OUT={work}/dump.json frama-c {src} -load-module {probe} -then -report
// EXPECT: present consolidated pP: CInvalidButDead
// EXPECT: present \[ Dead \] Assertion 'pP'
// CC_EXPECT: present pP=0
// OBSERVED: API level: True under the untried hypothesis pU plus a hypothesis-free False_and_reachable consolidate Invalid_but_dead ("Dead", classified PROVED); gcc reaches pP false with x == 1
#ifndef __FRAMAC__
#include <stdio.h>
#endif
void f(int x) {
  //@ assert pU: x > 0;
  //@ assert pQ: x > 1;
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
