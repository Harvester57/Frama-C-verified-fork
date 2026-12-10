#include <math.h>
#include <stdio.h>

int main(void) {
  int e1 = 0, e2 = 0;
  double r1 = frexp(-2.0, &e1);
  double r2 = frexp(2.0, &e2);
  if (r1 == -0.5 && e1 == 2 && r2 == 0.5 && e2 == 2) {
    printf("EXEC_OK KSA_MATH_01\n");
    return 0;
  }
  return 1;
}
