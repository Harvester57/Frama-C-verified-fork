#include <stddef.h>
#include <stdarg.h>
#include <stdio.h>

int vsum(int n, ...);

int main(void) {
  const wchar_t *ws = L"hello";
  int (*pvs)(int, ...) = &vsum;
  int r1 = printf("%.4s", "world");
  int r2 = printf("%.2d", 7);
  int s = pvs(3, 4);
  return r1 + r2 + s + (int)ws[0];
}

int vsum(int n, ...) {
  va_list ap;
  va_start(ap, n);
  int x = va_arg(ap, int);
  va_end(ap);
  return n + x;
}
