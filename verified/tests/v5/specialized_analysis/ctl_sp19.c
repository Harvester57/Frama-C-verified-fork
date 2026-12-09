struct S { int x; int y; };
int g;
int f(void) {
  struct S s = { g, 0 };
  return s.x;
}
int main(void) {
  return f();
}
