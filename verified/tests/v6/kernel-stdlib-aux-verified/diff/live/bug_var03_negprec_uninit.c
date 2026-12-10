#include <stdio.h>

/* Strictly UB-free up to bug_uninit_x: sscanf("abc", "%d", &x) fails to match
   and leaves x uninitialized (C99 7.19.6.2), yet Frama-C's synthesized sscanf
   contract unconditionally ensures \initialized(param0) and proves
   \initialized(&x) valid. */
int main(void) {
  int x;
  int r = sscanf("abc", "%d", &x);
  if (r == 0) {
    /*@ assert bug_uninit_x: \initialized(&x); */
    return r;
  }
  return 0;
}
