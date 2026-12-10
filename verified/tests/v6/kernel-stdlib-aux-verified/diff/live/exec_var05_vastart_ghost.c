#include <stdarg.h>
#include <stdio.h>

static int f(int n, ...) {
  va_list ap;
  va_start(ap, n);
  int x = va_arg(ap, int);
  va_end(ap);
  return x;
}

int main(void) {
  int r1 = f(1, 42);
  int r2 = f(1, 99);
  if (r1 == 42 && r2 == 99) {
    printf("EXEC_OK KSA_VAR_05\n");
    return 0;
  }
  return 1;
}
