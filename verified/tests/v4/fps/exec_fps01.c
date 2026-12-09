#include <stdio.h>
int f(int x) {
  int a[2] = { x, 0 };
  return a[0];
}
int main(void) {
  printf("f(5)=%d f(9)=%d\n", f(5), f(9));
  return 0;
}
