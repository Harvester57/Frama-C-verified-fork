#include <math.h>

int main(void) {
  int e = 0;
  double r = frexp(2.0, &e);
  /*@ assert ctl_frexp_pos: r >= 0.5 && r < 1.0; */
  return (r >= 0.5 && r < 1.0) ? 0 : 1;
}
