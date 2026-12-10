#include <stdio.h>

int main(void) {
  int a = 3, b = 5, x = 7;
  if ((a | b) == 7 && (a + b) == 8 && x == 7) {
    printf("EXEC_OK KSA_PRINT_06\n");
    return 0;
  }
  return 1;
}
