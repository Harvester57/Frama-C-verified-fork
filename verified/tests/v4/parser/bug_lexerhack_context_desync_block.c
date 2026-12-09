int main(void) {
  int T = 2;
  {
    typedef int T;
    T a = 1;
    (void)a;
  }
  int x = 10;
  int y = (T) - x;
  return y;
}
