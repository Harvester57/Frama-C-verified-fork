/* Issue #19 (Gauges_core, bug_gauges_absolute_pointer_wrap):
   gauges_domain.ml:fits_in_type skips the overflow range check for pointer
   types under -warn-unsigned-overflow, even though no alarm guards wrapping
   arithmetic on absolute-address pointers in Eva's semantics.
   Note: arithmetic on an absolute pointer is outside ISO C; unsoundness is
   specifically with respect to Eva's own wrapping absolute-address semantics.

   Native Eva (-eva-domains gauges -warn-unsigned-overflow): tracks p as
   16 - 1 * lam, intersecting to bottom with cvalue's wrapped pointer after
   300 decrements and marking the post-loop code Dead (0 alarms).
   Verified drop-in (verified-gauges): does not skip range checks for GTPtr,
   keeping post-loop code reachable and assert(wrapped == 1) Valid/Unknown. */
#include <stdint.h>
int main(void) {
  char *p = (char *)16;
  for (int i = 0; i < 300; i++) {
    p -= 1;
  }
  int wrapped = ((uintptr_t)p > 100);
  /*@ assert wrapped == 1; */
  return wrapped;
}
