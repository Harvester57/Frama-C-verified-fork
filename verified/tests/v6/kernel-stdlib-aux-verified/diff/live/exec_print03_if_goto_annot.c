#include <stdio.h>

static int f(int c) {
  int x = 0;
  if (c) {
    x = 1;
  } else {
    goto done;
  }
done:
  return x;
}

int main(void) {
  if (f(1) == 1 && f(0) == 0) {
    printf("EXEC_OK KSA_PRINT_03\n");
    return 0;
  }
  return 1;
}
