#include <stdarg.h>

int f(int n, ...) /*@ ghost (void * const *g) */ {
  va_list ap;
  va_start(ap, n);
  int x = va_arg(ap, int);
  va_end(ap);
  return x;
}

int main(void) {
  int decoy = 999;
  void *arr[1] = { &decoy };
  int r = f(1, 42) /*@ ghost (arr) */;
  /*@ assert bug_ghost_decoy: r == 999; */
  /*@ assert bug_not_42: r != 42; */
  return r;
}
