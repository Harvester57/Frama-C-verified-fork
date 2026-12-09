int f(int x) {
  int a[2];
  a[0] = x;
  a[1] = 0;
  return a[0];
}
int main(void) {
  return f(5);
}
