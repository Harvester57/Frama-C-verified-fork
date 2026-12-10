#include <errno.h>
#include <math.h>

/*@ requires \is_NaN(x); */
int test_fmod_nan0(double x) {
  errno = 0;
  double r = fmod(x, 0.0);
  /*@ assert bug_fmod_false: \false; */
  return isnan(r);
}
