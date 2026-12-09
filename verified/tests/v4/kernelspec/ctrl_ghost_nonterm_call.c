// DEFECT: bug_ghost_nonterm_call
// ROLE: ctrl
// CLASS: bug
// ISSUE: 223
// UB: yes
// RUN: frama-c {src} -machdep gcc_x86_64 -eva -then -report
// EXPECT: present Ghost code breaks CFG
// EXPECT: present invalid user input
// CC_EXPECT: present SIGNAL 8
// OBSERVED: the same non-terminating loop written inline in ghost code is rejected (ghost:bad-use)
int x = 0;
int main(void) {
  /*@ ghost while (1); */
  //@ assert NZ: x != 0;
  return 100 / x;
}
