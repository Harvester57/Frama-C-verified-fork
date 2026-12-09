int f(int x) {
  int a[2] = { x, 0 };
  return a[0];
}
int main(void) {
  return f(5) - f(9);
}
