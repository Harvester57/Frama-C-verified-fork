/* Issue #238 (div0 crash): constFoldBinOpToInt crashes with Division_by_zero
 * on loop unroll 1 / 0. */
int main(void) {
  int s = 0;
  /*@ loop unroll 1 / 0; */
  for (int i = 0; i < 2; i++) {
    s += i;
  }
  return s;
}
