/* Control for #251: no colliding user x_unfold_* variables; output matches 6303. */
#include <stdio.h>
int main(void)
{
  int y1 = 100, y2 = 200, y3 = 300;
  int y4 = 400, y5 = 500, y6 = 600;
  int s = 0;
  for (int i = 0; i < 3; i++) {
    int x = i;
    s += x + y1 + y2 + y3 + y4 + y5 + y6;
  }
  printf("%d\n", s);
  return 0;
}
