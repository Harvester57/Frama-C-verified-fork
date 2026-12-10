#include <math.h>
#include <stdio.h>

int main(void) {
  volatile float f2 = 2.0f;
  volatile double d2 = 2.0;
  volatile double d4 = 4.0;
  if (sqrtf(f2) == 0x1.6a09e6p+0f &&
      sqrt(d2) == 0x1.6a09e667f3bcdp+0 &&
      sqrt(d4) == 2.0) {
    printf("EXEC_OK KSA_MATH_03\n");
    return 0;
  }
  return 1;
}
