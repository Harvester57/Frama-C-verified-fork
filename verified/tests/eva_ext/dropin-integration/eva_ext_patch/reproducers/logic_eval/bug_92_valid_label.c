int main(void) {
  int r = 0;
  int n = 0;
L:
  r = 1;
  if (n++ < 0) goto L;
  {
    int y = 2;
    /*@ check c: \valid{L}(&y); */
    r = y;
  }
  return r;
}
