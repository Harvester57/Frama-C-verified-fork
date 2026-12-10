/*@ requires x < 0 && y == 1;
  @ ensures A: (x & y) <= 0;
  @*/
void f_bitrange_zero(int x, int y) {
  (void)x;
  (void)y;
}
