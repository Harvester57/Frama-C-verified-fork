int ia[16] = {7, 7};   /* ia[2..15] == 0 */

int main(void) {
  ((unsigned char *)ia)[6] = 1;   /* ia[1] becomes 0x00010007 */
  /* Same set with at most 8 offsets: Eva enumerates them (Tr_offset.Set). */
  /*@ check q1: \subset(ia[0], ia[1 .. 8]); */
  return 0;
}
