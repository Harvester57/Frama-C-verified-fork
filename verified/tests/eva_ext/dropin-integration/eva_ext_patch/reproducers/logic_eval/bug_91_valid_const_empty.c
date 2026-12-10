int main(void) {
  int x = 0;
  const int *p = &x;
  /*@ check c1: \valid(p + (1 .. 0)); */
  return *p;
}
