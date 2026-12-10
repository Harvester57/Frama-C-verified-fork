#include <errno.h>
#include <math.h>
#include <stdio.h>

int main(void) {
  volatile double dy = 0x1p-1074, dx = 2.0;
  volatile float fx = -0x1.9fe368p6f, px = 10.0f, py = 40.0f;
  errno = 0;
  double r1 = atan2(dy, dx);
  int ok1 = (r1 == 0.0 && errno == ERANGE);
  errno = 0;
  float r2 = expf(fx);
  int ok2 = (r2 > 0.0f && errno == ERANGE);
  errno = 0;
  float r3 = powf(px, py);
  int ok3 = (isinf(r3) && errno == ERANGE);
  if (ok1 && ok2 && ok3) {
    printf("EXEC_OK KSA_MATH_04\n");
    return 0;
  }
  return 1;
}
