int main(void) {
  unsigned char c = 0;
  /*@ check c1: (_Bool)c == 0; */
  return (int)(_Bool)c;
}
