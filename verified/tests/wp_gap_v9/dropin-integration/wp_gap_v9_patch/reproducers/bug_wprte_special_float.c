#ifndef __FRAMAC__
#include <math.h>
#include <stdio.h>
#endif

/*@ requires \is_finite(x) && \is_finite(y); */
double f_wprte(double x, double y) {
  return x + y;
}

#ifndef __FRAMAC__
int main(void) {
  double r = f_wprte(1e308, 1e308);
  printf("finite=%d\n", isfinite(r) ? 1 : 0);
  return 0;
}
#endif
