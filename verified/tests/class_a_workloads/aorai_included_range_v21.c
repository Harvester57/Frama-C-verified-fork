void f(void) {}

int main(int c, int n) {
  f();
  if (c) {
    f();
    f();
    for (int i = 0; i < n; i++) {
      f();
    }
  } else {
    for (int i = 0; i < n; i++) {
      f();
    }
  }
  return 0;
}
