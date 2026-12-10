#include <math.h>

int control_sqrt_4(void) {
  double r = sqrt(4.0);
  /*@ assert ctl_sqrt4_exact: r == 2.0; */
  return (r == 2.0);
}
