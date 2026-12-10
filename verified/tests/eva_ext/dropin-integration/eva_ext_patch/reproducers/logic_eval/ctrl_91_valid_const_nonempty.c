int main(void) {
  int x = 0;
  const int *p = &x;
  /*@ check c1: \valid_read(p); */
  /*@ check c2: !\valid(p); */
  return *p;
}
