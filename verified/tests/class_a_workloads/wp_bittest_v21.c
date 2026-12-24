/*@ requires x >= 0 && ((x & (1 << 3)) != 0);
    ensures x >= 8; */
int f_bittest(int x) {
  return x;
}
