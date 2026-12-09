// DEFECT: bug_cycle_memo_order
// ROLE: ctrl
// CLASS: bug
// ISSUE: 212
// UB: no
// EXPECTED_DIVERGENCE: D live CValid verified CValidUnderHyp
// RUN: frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -report
// RUN: DIFF_PROBE_MODE=script DIFF_QUERY=A,D;D,A DIFF_PROBE_OUT={work}/dump.json frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -load-module {probe}
// EXPECT: present \[ Valid \] Assertion 'D'
// EXPECT: present \[ Valid \] Assertion 'C'
// EXPECT: present order 1 consolidated D: CValid\b
// EXPECT: present order 2 consolidated D: CValid\b
// CC_EXPECT: present D=1 D=1
// CC_EXPECT: absent D=0
// OBSERVED: fully proved variant (x = input() dropped): D Valid in every query order and true at run time; the verified model answers Valid_under_hyp on the A <-> D cycle (sound refinement, recorded as an expected divergence)
#ifdef __FRAMAC__
#define OBSERVE(tag, c)
#else
#include <stdio.h>
#define OBSERVE(tag, c) printf("%s=%d\n", tag, (int)(c))
#endif

void f(int n) {
  int x = 42;
  /*@ loop invariant A: x == 42;
      loop assigns i, x;
  */
  for (int i = 0; i < n; i++) {
    OBSERVE("D", x == 42);
    //@ assert D: x == 42;
    //@ assert C: x == 42;
  }
}

#ifndef __FRAMAC__
int main(void) {
  f(2);
  return 0;
}
#endif
