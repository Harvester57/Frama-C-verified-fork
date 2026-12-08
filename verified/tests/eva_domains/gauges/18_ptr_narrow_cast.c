/* Issue #18 (Gauges_core, bug_gauges_pointer_narrow_cast):
   gauges_domain.ml:fits_in_type keeps a pointer gauge across a narrowing
   integer cast (e.g. to unsigned char).

   Concretely: p = a + 3, e = (unsigned char)(uintptr_t)p truncates p to
   [0..255], so u = e != (uintptr_t)p on 64-bit (else branch is taken,
   reached == 1).

   Native Eva (-eva-domains gauges): preserves p's pointer gauge through
   unsigned char, proving u == (uintptr_t)p always true (else branch Dead)
   and check(reached == 0) Valid with 0 alarms.
   Verified drop-in (verified-gauges): drops the pointer gauge on the
   narrowing integer cast, keeping the else branch reachable (Unknown). */
#include <stdint.h>
char a[16];
int main(void) {
  char *p = a + 3;
  unsigned char e = (unsigned char)(uintptr_t)p;
  uintptr_t u = (uintptr_t)e;
  int reached = 0;
  if (u == (uintptr_t)p) {
    reached = 0;
  } else {
    reached = 1;
  }
  /*@ check reached == 0; */
  return reached;
}
