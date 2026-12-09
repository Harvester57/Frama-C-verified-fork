// DEFECT: bug_cycle_memo_order
// ROLE: bug
// CLASS: bug
// ISSUE: 212
// UB: no
// RUN: frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -report
// RUN: DIFF_PROBE_MODE=script DIFF_QUERY=A,D;D,A DIFF_PROBE_OUT={work}/dump.json frama-c {src} -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -then -load-module {probe}
// EXPECT: present \[ Valid \] Assertion 'D'
// EXPECT: present \[ - \] Assertion 'C'
// EXPECT: present order 1 consolidated D: CValid\b
// EXPECT: present order 2 consolidated D: CValidUnderHyp
// CC_EXPECT: present D=1 D=0
// OBSERVED: WP + report print D Valid although C (after x = input()) is unproved; querying D before A gives Valid_under_hyp (one process, memo cleared between orders); gcc/clang with input() == 0: D is false at iteration 2
#ifdef __FRAMAC__
#define OBSERVE(tag, c)
#else
#include <stdio.h>
#define OBSERVE(tag, c) printf("%s=%d\n", tag, (int)(c))
#endif
int input(void);

void f(int n) {
  int x = 42;
  /*@ loop invariant A: x == 42;
      loop assigns i, x;
  */
  for (int i = 0; i < n; i++) {
    OBSERVE("D", x == 42);
    //@ assert D: x == 42;
    x = input();
    //@ assert C: x == 42;
  }
}

#ifndef __FRAMAC__
int input(void) { return 0; }
int main(void) {
  f(2);
  return 0;
}
#endif
