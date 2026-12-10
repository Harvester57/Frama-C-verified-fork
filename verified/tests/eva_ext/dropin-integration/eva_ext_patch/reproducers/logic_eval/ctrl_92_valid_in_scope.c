int main(void) {
  int r = 0;
  int n = 0;
L:
  r = 1;
  if (n++ < 0) goto L;
  /*@ check c: \valid{L}(&r); */
  return r;
}
