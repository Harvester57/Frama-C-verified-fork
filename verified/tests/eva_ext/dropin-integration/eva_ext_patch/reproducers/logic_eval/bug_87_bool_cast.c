int main(void) {
  unsigned char c = 2;
  /*@ check c1: (_Bool)c == 1; */
  return (int)(_Bool)c;
}
