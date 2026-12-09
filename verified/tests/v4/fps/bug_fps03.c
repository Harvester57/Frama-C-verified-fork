int g;
int f(int n, int x, int y) {
  if (n <= 0) {
    g = x;
    return x;
  }
  return f(n - 1, y, y);
}
int main(int c, int x, int y) {
  int n = c ? 1 : 0;
  return f(n, x, y);
}
