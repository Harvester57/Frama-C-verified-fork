#include <errno.h>
#include <math.h>

int control_fmod_normal(void) {
  errno = 0;
  double r = fmod(5.0, 2.0);
  /*@ assert ctl_fmod_normal: \is_finite(r) && errno == 0; */
  return (r == 1.0);
}
