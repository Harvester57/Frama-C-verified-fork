// DEFECT: bug_reduc_nan_false
// ROLE: ctrl
// CLASS: bug
// ISSUE: 224
// UB: no
// RUN: frama-c {src} -warn-special-float none -eva -then -print -no-unicode -ocode {work}/out.c
// CAPTURE: out.c
// RUN: frama-c {work}/out.c -wp -wp-prover alt-ergo -wp-timeout 20 -wp-par 1 -wp-prop A3
// EXPECT: absent Reduc
// EXPECT: present Proved goals: 0 / 1
// CC_EXPECT: present A3=0
// OBSERVED: without -reduc no \false is injected and A3 stays unproved
#ifndef __FRAMAC__
#include <stdio.h>
#endif
volatile int v = 1;
int main(void) {
  double z = 0.0;
  z = z / z;
  int r = v;
  int t = 10 / r;
  //@ assert A3: z == 42.0;
#ifndef __FRAMAC__
  printf("isnan=%d A3=%d\n", z != z, z == 42.0);
#endif
  return t;
}
