#include <errno.h>
#include <math.h>
#include <stdio.h>

int main(void) {
  volatile double vn = NAN, vi = INFINITY;
  errno = 0;
  double r1 = fmod(vn, 0.0);
  int e1 = errno;
  errno = 0;
  double r2 = fmod(vi, vn);
  int e2 = errno;
  errno = 0;
  double r3 = fmod(5.0, 2.0);
  if (isnan(r1) && e1 == 0 && isnan(r2) && e2 == 0 && r3 == 1.0 && errno == 0) {
    printf("EXEC_OK KSA_MATH_02\n");
    return 0;
  }
  return 1;
}
