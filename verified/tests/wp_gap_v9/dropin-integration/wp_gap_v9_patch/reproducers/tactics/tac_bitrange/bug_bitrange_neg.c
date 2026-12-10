#ifndef __FRAMAC__
#include <stdio.h>
#endif

/*@ requires x <= -6 && y >= 0;
  @ ensures B: (x & y) <= -5;
  @*/
void f_bitrange_neg(int x, int y) {
  (void)x;
  (void)y;
}

#ifndef __FRAMAC__
int main(void) {
  int x = -6;
  int y = 0;
  int r = x & y;
  printf("r=%d le=%d\n", r, r <= -5);
  return 0;
}
#endif
