#include <stdio.h>

int main(void) {
  volatile int a = 3, b = 2;
  double r = ((double)a) / b;
  int i = a / b;
  if (r == 1.5 && i == 1) {
    printf("EXEC_OK KSA_PRINT_02\n");
    return 0;
  }
  return 1;
}
