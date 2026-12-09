#include <stdio.h>
int x = 0, y = 0;
int f(int cond, int a, int b) {
  if (cond) {
    do {
      do { x++; b--; } while (b > 0);
      a--;
    } while (a > 0);
  } else {
    y = 1;
  }
  return y;
}
int main(void) {
  printf("f(1,1,1)=%d\n", f(1, 1, 1));
  return 0;
}
