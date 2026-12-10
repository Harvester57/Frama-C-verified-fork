int ia[16] = {7, 7};   /* ia[2..15] == 0 */

int main(void) {
  ((unsigned char *)ia)[6] = 1;   /* ia[1] becomes 0x00010007, ia[0] stays 7 */
  /* ia[1 .. 9]: ia[1] == 0x00010007 and ia[2..9] == 0, so 7 is not in the set. */
  /*@ check p1: \subset(ia[0], ia[1 .. 9]); */
  /*@ check p0: \subset(ia[0], ia[0 .. 9]); */
  return 0;
}
