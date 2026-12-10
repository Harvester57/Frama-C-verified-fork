#include <stdarg.h>

int f(int n, ...) {
  va_list ap;
  va_start(ap, n);
  int x = va_arg(ap, int);
  va_end(ap);
  return x;
}

int main(void) {
  int r = f(1, 42);
  /*@ assert ctl_real_arg: r == 42; */
  return r;
}
