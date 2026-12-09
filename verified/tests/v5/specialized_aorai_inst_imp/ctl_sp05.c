void f(void) {}
int main(int c, int n) {
  f();
  if (c) {
    for (int i = 0; i < n; i++) {
      f();
    }
  } else {
    f();
    f();
    for (int i = 0; i < n; i++) {
      f();
    }
  }
  return 0;
}
