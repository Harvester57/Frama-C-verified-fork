#include <float.h>
#include <math.h>
#ifdef __FRAMAC__
#include <math.c>
#endif

int main(void) {
  int ok = isfinite(1.0);
  /*@ assert ctl_finite_one: ok != 0; */
  return ok;
}
