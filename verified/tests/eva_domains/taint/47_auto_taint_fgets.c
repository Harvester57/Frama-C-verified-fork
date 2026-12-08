/* Issue #47 (Taint_core): with -eva-taint-auto, fgets only taints the
   first byte of the buffer (sizeof(char) bits of the char * formal).

   Concretely true: fgets(buf, 16, stdin) may write user input into
   buf[0..15], so buf[1] (hence c1) depends on the input:
   !\tainted(auto:c1) is false, as is !\tainted(auto:c0).
   other is never written by fgets: !\tainted(auto:o0) is true.

   Native Eva: only bits 0..7 of buf are put in the "auto" namespace, so
   !\tainted(auto:c1) is proved Valid. */

#include <stdio.h>

int main(void) {
  char buf[16] = {0};
  char other[4] = {0};
  char *r = fgets(buf, 16, stdin);
  char c0 = buf[0];
  char c1 = buf[1];
  char o0 = other[0];
  /*@ check control_c0: !\tainted(auto:c0); */
  /*@ check defect: !\tainted(auto:c1); */
  /*@ check control_other: !\tainted(auto:o0); */
  return (r != 0) + (int)c0 + (int)c1 + (int)o0;
}
