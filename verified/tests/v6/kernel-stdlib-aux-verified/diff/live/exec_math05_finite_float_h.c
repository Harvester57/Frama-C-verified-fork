#include <float.h>
#include <math.h>
#include <stdio.h>

int main(void) {
  if (isfinite(DBL_MAX) != 0 && isfinite(1.0) != 0 &&
      sizeof(FLT_MAX) == sizeof(float) && DBL_MANT_DIG == 53) {
    printf("EXEC_OK KSA_MATH_05\n");
    return 0;
  }
  return 1;
}
