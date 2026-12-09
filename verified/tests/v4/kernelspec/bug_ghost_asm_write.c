// DEFECT: bug_ghost_asm_write
// ROLE: bug
// CLASS: bug
// ISSUE: 222
// UB: no
// OBSERVED: ghost inline assembly writing non-ghost x / clobbering memory is accepted upstream; patched rejects with ghost:bad-use
#ifndef __FRAMAC__
#include <stdio.h>
#endif
int x = 0;
int main(void) {
  /*@ ghost __asm__ volatile ("" : "=m"(x) : : "memory"); */
  return x;
}
