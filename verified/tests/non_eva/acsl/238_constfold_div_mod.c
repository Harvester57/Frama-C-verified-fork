/* Issue #238 (div/mod): Logic_utils.constFoldBinOpToInt uses Euclidean div/mod
 * (-7/2 -> -4, -7%2 -> 1) instead of C/ACSL truncating (-3, -1). */
int main(void) {
  int s = 0;
  /*@ loop unroll (-7 / 2 + 13); */
  for (int i = 0; i < 10; i++) {
    s += i;
  }
  /*@ assert s == 45; */
  return s;
}
