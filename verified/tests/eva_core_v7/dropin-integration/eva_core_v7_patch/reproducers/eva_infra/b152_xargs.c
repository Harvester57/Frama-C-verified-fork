#include <stdlib.h>
void *two_arg(size_t n, int tag) { (void)n; (void)tag; return 0; }
int main(int c) {
  void *(*fp)(size_t, int) = c ? &two_arg : (void *(*)(size_t, int))&malloc;
  void *p = fp(16, 42);
  return p != 0;
}
