#ifndef __FRAMAC__
#include <stdio.h>
#endif

/*@ requires x < 0 && y == 1;
  @ ensures A: (x & y) <= 0;
  @*/
void f_bitrange_zero(int x, int y) {
  (void)x;
  (void)y;
}

#ifndef __FRAMAC__
int main(void) {
  int x = -1;
  int y = 1;
  int r = x & y;
  printf("r=%d le=%d\n", r, r <= 0);
  return 0;
}
#endif
