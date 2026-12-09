int main(void) {
  int T = 2;
  {
    typedef int U;
    U a = 1;
    (void)a;
  }
  int x = 10;
  int y = (T) - x;
  return y;
}
