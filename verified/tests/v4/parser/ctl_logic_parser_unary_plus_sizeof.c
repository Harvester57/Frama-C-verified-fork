int main(void) {
  char c = 0;
  int n = (int)sizeof(c);
  /*@ assert both_1: n == sizeof(c); */
  return n;
}
