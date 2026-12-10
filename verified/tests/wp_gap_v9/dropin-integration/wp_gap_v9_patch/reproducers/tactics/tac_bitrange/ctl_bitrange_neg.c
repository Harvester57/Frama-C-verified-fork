/*@ requires x <= -6 && y >= 0;
  @ ensures B: (x & y) <= -5;
  @*/
void f_bitrange_neg(int x, int y) {
  (void)x;
  (void)y;
}
