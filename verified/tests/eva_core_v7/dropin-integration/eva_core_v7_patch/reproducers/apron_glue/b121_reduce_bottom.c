int main(void) {
  int x = 0;
  int r = 0;
  for (int i = 0; i < 2; i++) {
    x = i * 2;
    if (x == 1) {
      r = x + 1;
    }
  }
  /*@ assert r == 0; */
  return r;
}
