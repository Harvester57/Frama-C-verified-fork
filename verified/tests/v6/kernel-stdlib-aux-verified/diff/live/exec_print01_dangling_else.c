#include <stdio.h>

static int classify(int a, int n, int d) {
  int x = 0;
  if (a) {
    while (n > 0)
      if (d) break;
  } else {
    x = 2;
  }
  return x;
}

int main(void) {
  if (classify(0, 0, 0) == 2 && classify(0, 1, 0) == 2 &&
      classify(1, 0, 0) == 0 && classify(1, 1, 1) == 0) {
    printf("EXEC_OK KSA_PRINT_01\n");
    return 0;
  }
  return 1;
}
