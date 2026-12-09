int g;
int f0(int x) {
  g = x;
  return x;
}
int f1(int n, int x, int y) {
  if (n <= 0) return f0(x);
  return f0(y);
}
int main(int c, int x, int y) {
  int n = c ? 1 : 0;
  return f1(n, x, y);
}
