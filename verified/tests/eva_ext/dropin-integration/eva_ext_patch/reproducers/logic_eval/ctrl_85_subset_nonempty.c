int main(void) {
  int x = 2;
  /*@ check c: \subset(x, (0 .. 5)); */
  return x;
}
