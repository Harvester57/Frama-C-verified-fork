int f(int a, int b) { return a + b; }
int g(int a, int b) { return a - b; }
int main(int c) {
  int y = 20;
  int (*fp)(int, int) = c ? &f : &g;
  return fp(10, y);
}
