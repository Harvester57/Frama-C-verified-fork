/* Issue #47, scanf variant (Taint_core): with -eva-taint-auto, the "%s"
   conversion of scanf only taints the first byte of the destination
   (sizeof(char) bits of the char * argument).

   Concretely true: scanf("%d %7s", &x, s) may write user input into x and
   into s[0..7], so s3 = s[3] depends on the input: !\tainted(auto:s3) is
   false, as is !\tainted(auto:x).
   z is never written by scanf: !\tainted(auto:z) is true.

   Native Eva: only bits 0..7 of s are put in the "auto" namespace, so
   !\tainted(auto:s3) is proved Valid. */

#include <stdio.h>

int main(void) {
  int x = 0, z = 0;
  char s[8] = {0};
  int n = scanf("%d %7s", &x, s);
  char s3 = s[3];
  /*@ check defect: !\tainted(auto:s3); */
  /*@ check control_x: !\tainted(auto:x); */
  /*@ check control_z: !\tainted(auto:z); */
  return n + x + z + s3;
}
