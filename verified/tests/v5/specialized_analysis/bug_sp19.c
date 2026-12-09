int g;
int f(void) {
  int a[2] = { g, 0 };
  return a[0];
}
int main(void) {
  return f();
}
