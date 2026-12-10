/* Issue #251: -ulevel copies locals as x_unfold_k without freshness check,
   capturing user variables in -print/-ocode output (6303 vs 5905). */
#include <stdio.h>
int main(void)
{
  int x_unfold_1 = 100, x_unfold_2 = 200, x_unfold_3 = 300;
  int x_unfold_4 = 400, x_unfold_5 = 500, x_unfold_6 = 600;
  int s = 0;
  for (int i = 0; i < 3; i++) {
    int x = i;
    s += x + x_unfold_1 + x_unfold_2 + x_unfold_3 + x_unfold_4 + x_unfold_5 + x_unfold_6;
  }
  printf("%d\n", s);
  return 0;
}
