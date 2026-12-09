#include <stdio.h>
int f(int flag, int x) {
  if (flag == 1 && x <= 0) return 0;
  printf("flag=%d x=%d x_gt_0=%d\n", flag, x, x > 0 ? 1 : 0);
  return 1;
}
int main(void) {
  f(0, -5);
  return 0;
}
